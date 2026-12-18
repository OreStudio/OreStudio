![ore_studio-v0.0.31-fx-surface.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-fx-surface.png)

*A party's published EUR/USD volatility surface: expiry across, delta strike in depth, volatility up. The Stale tag is the server's verdict that the quotes it was fitted from are no longer current.*

*December 2026*

Sprint 31 set out to value the portfolio against ORE's own numbers and to finish the screens that read the market and the grid. Volatility surfaces reached the parties: a party reads its published FX surfaces and its interest rate swaption cube, drawn as surfaces with the health of each fit, and the Greek reports now run. Valuation came into the product: a run names the engine it uses, a composite report compares two engines on one cut, a report excludes each trade its market cannot answer, and every analytic a risk configuration asks for now runs. ORE 1.8.18 is integrated on three platforms, and a fresh Acme tenant provisions with no faults. Every writer of a temporal entity now stores its sets through one generated write function, and every fixing reaches the store by one path. A person can sign up and sign in through an external identity provider, and the DQ pipeline has its first screens in ores.web. The comparison of the generated trades against ORE's own NPVs and the grid screens did not ship. Both are in the product backlog.

---


# ✅ Highlights

-   **Volatility surfaces reach a party, for FX and interest rates.** A party reads its published FX surfaces as a list and a record page, with the grid drawn as a surface, the fit's health and the sources it was built from. Interest rates ran the whole chain: one engine derives volatility from a history, a party calibrates and publishes a swaption cube from it, the provisioning publishes it beside the FX surfaces, and the swaption and cap books price from it. USD swaptions derive from the Federal Reserve's public par yield series.
-   **The Greeks run.** A sensitivity report reaches ORE with documents generated from the run's own market configuration and a stored table of shift sizes, so the delta, gamma, vega and rho ladders write their sensitivities. The allow-listed scripted Monte Carlo products price on ORE's CPU device rather than its classic engine, which took the Acme UK delta ladder from 1,201 s to 206 s.
-   **Valuation came into the product.** A run names its engine, a composite report compares two engines, a report excludes each trade its market cannot answer, and every analytic a configuration asks for runs. ORE 1.8.18 came in on three platforms.
-   **The writers converged.** One generated write function stores every set of a temporal entity, one writer per platform states every instant, and one path writes every fixing. Each removed a class of private copies.
-   **A fresh environment comes up clean.** The Acme provisioning ends with no fault and every report able to run, so a new environment is a known state.
-   **The merge flow stayed fast.** 663 PRs merged, with a median of 7 minutes from open to merge over the 672 PRs GitHub reports merged since 2026-11-24. Merges ran on every day but one.


# 🛠️ Key Improvements


## Financial Features

-   **Write every set of a temporal entity through one generated write function**: Every set of a temporal entity is written through one generated write function, so an edit, an ingest, a derived source, a DQ publication, a trade population, an import and a migration share one way into the store.
-   **Store the IBOR indices each party's market configuration needs**: Each party's stored market configuration is closed over its IBOR data: every cap surface finds its index, every index finds its projection curve, and every curve a trade references is a curve the market builds.
-   **Generate a trade's schedule in bulk**: A trade's stated rules become the dates it fixes and pays on, for many trades at once, computed by the store's own code.
-   **Show the terms of every instrument type**: A person opens any trade in ores.web and reads its instrument terms, whatever its type, as long as a table holds that type.

![ore_studio-v0.0.31-scripted-trade.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-scripted-trade.png)

*A scripted variance swap's terms: its event schedule and the parameters of its script, each with its declared type and value.*

-   **Keep unvaluable trades in a manual valuation book**: Every type a table holds exists in a tenant, so its lifecycle (amend, cancel, expiry, history) can be tested, and report runs stay clean.
-   **Store every convention calendar as a platform code**: A convention in the reference data names its calendars in one vocabulary, the platform's calendar codes, and every one of them is a calendar the platform defines.


## Market Data & Curves

-   **Read a party's published surfaces**: A person reads a party's published volatility surfaces the way they read its published curves: a list, and a record page that shows each surface with its associated details, such as the blueprint, the model, the option convention at each tenor, the sources it was built from and its calibration error.

![ore_studio-v0.0.31-fx-surface-health.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-fx-surface-health.png)

*Each published surface opens on its health, here USD/HKD's: the fit's worst error, the pillars within tolerance, and the butterfly and calendar arbitrage checks.*

-   **Derive and publish USD swaptions from a public par yield series**: On a fresh tenant the derived interest rate source announces its 180 USD swaption quotes and derives none, because the store holds no term fixing of USD.
-   **Measure what the generated population answers today**: A report over the trades the generator books runs to completion, and ORE values every generated trade type from market data the system holds.
-   **Bring the market data journeys up to the delivered state**: The four stale journey pages and the two stale seed comments state the calibration, publish, manual mark and withdrawal work that the tree already holds.
-   **Publish every kind of derived market object through one lifecycle**: ores.marketdata holds one implementation of the raise, the decide, the apply and the notice, parameterised by a kind declaration.
-   **Withdraw a forward set or a volatility surface**: Every kind that publishes can take a published set out of use.
-   **Derive term indices from their overnight curves**: A currency whose market serves only an overnight index can still price a trade that floats on the term index of that currency: the term index's fixings are derived from its overnight curve, so the trade has a curve to discount and project with.
-   **Provision a fresh Acme tenant without faults**: A fresh database, the vault, the services and the Acme provisioning end with every step complete and no warning, and the reports that provisioning schedules can export their market data.
-   **Wait for a slow market data export**: A report run waits for a slow market data export for as long as its step allows, instead of failing after the 30 second default request timeout.
-   **Value only the trades the market can answer**: A report values the trades whose market data the system can answer, and states plainly why it left the others out.

![ore_studio-v0.0.31-left-out.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-left-out.png)

*A run's Left out tab, here for a book the market answered in full: 35 trades in scope, 35 valued, none left out. A book with trades left out states why.*

-   **Every market data item has one owner**: A person can tell who owns a market data item, and the store refuses an item that two sources both claim.
-   **Clear the market data snags the derivation arc left**: The market data path carries no known defect that the product backlog still holds.
-   **Gather the curves and fixings the generated swaps and FX averages need**: A person who runs a report over the trades the generator books for Acme sees every interest rate and FX trade valued by ORE, or sees it left out of the population or the run with its cause named.
-   **Derive volatility from a history, and serve it through the lifecycle**: No feed the platform reads offers a volatility quote, for any asset class.
-   **Build and publish a currency's curve families**: A party holds several curve families per currency, one per funding basis, and every member is built from its own market.
-   **Put the interest rate surface in front of a party**: A party provisioned with the demonstration profile holds a published interest rate volatility surface beside its FX ones: the provisioning run calibrates and publishes it, the party reads it as a grid, the acts screen names each publish, and a fresh provisioning shows both kinds without any hand-written step.

![ore_studio-v0.0.31-ir-surface.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-ir-surface.png)

*A party's GBP swaption cube at the money, drawn as a plane: expiry against swap term, the height and the colour being the volatility.*

![ore_studio-v0.0.31-ir-skew.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-ir-skew.png)

*The same surface by skew: for one expiry, each term across the five strike levels, with its slope per standard deviation.*

![ore_studio-v0.0.31-ir-ladder.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-ir-ladder.png)

*The ladder view states each point of one strike level in basis points of normal volatility, and marks in amber each cell that one of the surface's health measures names.*

-   **Clean up after the public history replay**: The replay of the public history merged with its long provisioning runs unfinished.
-   **Clear the volatility surface snags**: The surface work of sprint 31 leaves no open proof and no untriaged finding.
-   **See the latent market and what went wrong building it**: A super admin opens one screen beside the market board and sees the produced side of the market.
-   **Give each party only the market data it subscribes to**: The platform knows exactly which market data each party uses, so that it can charge each party for its use.
-   **Clear the latent market snags**: A person who reads the latent market sees each object drawn, not only tabled, and can tell whether it gets better or worse: they open a latent FX surface, curve or spot and see its shape now, and beside it the same object before a settings change.
-   **Record the latent market as time series**: A person troubleshooting a latent object that stopped behaving opens it and sees its last hour: its grade over time, how each point moved, and the object at the last good sample against the first bad one.
-   **Fix the foundations of synthetic volatility**: A user who watches the synthetic market sees each volatility surface evolve with its own underlying, the way a real surface does, and sees one pattern behind every asset class.
-   **Price every generated trade, and the FX options**: On 2026-12-15 the 21:40 Headline round valued 633 of 701 trades.
-   **A publication does not need twenty-eight notices**: The bell carries the whole market data publication run.
-   **Read a curve as a shape over tenors and time**: A person reads a curve's history as a shape.
-   **A notification states a sentence, and opens the screen it is about**: Two things about the inbox's notifications, both visible the moment one arrives.


## Security & Tenancy

-   **Attribute a break on main to its owner**: A session that meets a break on main names its owner in one pass, proves the mechanism, and decides whether the fix belongs inline or with the environment that made it.
-   **Sign a person up and in through an external identity provider**: A person who has never used ORE Studio opens the sign-in screen, chooses Continue with Google, approves ORE at Google, and arrives in ORE Studio with an account the deployment's registration policy allows: in its tenant, with its party and role, or on the screen that says the account waits for an approval.

![ore_studio-v0.0.31-sign-in.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-sign-in.png)

*The sign-in screen offers each configured identity provider, here Google and a test provider, above the username and password.*

-   **Keep a secret encrypted, with its key outside the system**: ORE already needs one secret it cannot do without: the client secret that a provider's token exchange presents.
-   **A fresh database comes up in one run**: A freshly recreated database reaches a running fleet inside the start limits, and a tenant provision finishes without a step timing out.


## Compute & Storage

-   **Choose a run's engine per app, and take up ORE 1.8.18**: A run says which engine computes it, and the choice is the one somebody made.
-   **Run every analytic a report configuration asks for**: A report run gives ORE every analytic its risk report configuration asks for, with every input file each analytic names.

![ore_studio-v0.0.31-rho-ladder-run.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-rho-ladder-run.png)

*A Rho Ladder run and the 24.3 KiB sensitivity report it wrote. The web lists and serves the file; it does not yet draw the sensitivities.*

-   **Housekeeping: bound every store the system keeps**: No store the system keeps grows without bound: each one has a declared policy, held as data and visible on a screen, and a mechanism that applies it.

![ore_studio-v0.0.31-housekeeping.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-housekeeping.png)

*Housekeeping lists every store with its bound, the action that keeps it, its size and its last sweep; two stores are still unbounded.*

-   **Sync every service's logs to the telemetry store**: Every service's log records reach the telemetry store through one path, the telemetry sink, behind an option that is off by default.


## Web & Journeys

-   **Settle the assistant's inference server and its conversations**: A person signed in to ores.web asks the assistant, in a panel of ores.web, about what ORE can do and, later, to do it.
-   **Manage the product approval matrix**: A risk or reference data administrator reads and changes the product approval matrix from the web, at the party and at the book.
-   **Manage books and portfolios in reference data**: A reference data administrator finds every book and every portfolio of the party from the Reference data menu, opens the page of one, and reaches from it the acts the system has: the product types a book carries, the correction of a book or a portfolio, and the history of each.

![ore_studio-v0.0.31-books.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-books.png)

*The party's books, each with its portfolio, status, purpose and functional currency, the manual valuation books among them.*

-   **Give a party a fixings manager**: A party's operations open one screen and see every day its live trades fix on, marked with the days no series holds, and enter the fixing those days need with the reason for it and an explanation.
-   **Take up the vite and semver bumps**: Bring the web client onto vite 8.4.4 and semver 7.8.6, which Dependabot proposed in PR 5712 and PR 5698, through one commit the commit provenance rule accepts.


## Codegen & Tooling

-   **Report the timescaledb library from the server that is running**: `compass db status` reports the timescaledb library of the server that is running.
-   **Take the newest compass release**: One compass, installed once, answering every environment on one port: a person or an agent asks the same question and reads its own environment's documents together with the ones compass itself owns, without naming a checkout that belongs to another environment.


## Data, SQL & Quality

-   **Pick up the v0.0.30 release across the fleet**: This environment runs the released toolchain and the released ports, and the database move to PostgreSQL 19 is proven here and waits on the one package that blocks it.
-   **Show and drive the DQ pipeline in ores.web**: The publishing model is settled, documented and implemented, and the design of what a person sees is signed off.

![ore_studio-v0.0.31-dq-publications.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/assets/images/ore_studio-v0.0.31-dq-publications.png)

*The publications log: each DQ run, who ran it, how many datasets it dispatched, and the rows it inserted, updated and skipped.*

-   **Seed the public history from a DQ snapshot with a moving horizon**: Every environment reaches the same years of daily public history without asking the publishers for it again.
-   **Replay the public history through the official adapter**: Every fixing the store holds reaches it by one path, whether the publisher sent it today or years ago.
-   **A DQ dataset installs only under accepted terms**: A dataset cannot put values into a system whose administrator has not accepted the terms those values come under.
-   **Vault provision asks for terms the bootstrap accepts**: After a database recreate, `compass vault provision` prints the sixteen publishers whose terms nobody accepted and a page of instructions to accept each one by hand, signed in as an administrator.


## Build, CI & Testing

-   **Install one DQ dataset out of its bundle**: A bundle stays the place a dataset belongs, so the catalogue, the reports and the licence check all see it there.
-   **Consume ORE Studio as a CMake package**: A downstream project, Hedgr first, builds against an installed ORE Studio development package: it calls find\_package(OreStudio CONFIG) and links ores:: targets, and each target carries its own include path, its ORE Studio dependencies and its third-party dependencies.
-   **Green the nightly and the compass check**: Make continuous integration report a true state on Linux, macOS and Windows, so a red result names a defect in the code rather than a defect in the pipeline.


## Agile & Documentation

-   **Open sprint 31**: Sprint 31 is open: it is the current sprint in the version manifest and the agile index, its mission is stated, and every story sprint 30 left behind sits in the product backlog's inbox for triage.
-   **Sprint health review**: Review the health of sprint 31 at its close: goal alignment, load, PR velocity, story and task balance, and focus, with a verdict per dimension.
-   **State every instant through one writer on each side**: One writer per platform states every instant, and no module restates the shape.


## Other

-   **Compose a report from other reports, and compare two engines with it**: A person relates several reports and reads one answer from them.
-   **A fresh environment signs in with the standard password**: Every provisioning path leaves the well-known administrator with the project's standard password, so a recreated environment answers to the credentials the recipes state.


# ⚠️ Known Issues & Postponed

-   **Publish the discount curve, and build projection curves off it** (ABANDONED): deferred.
-   **Simulate a latent interest rate volatility surface** (ABANDONED): deferred.
-   **The comparison of the generated trades against ORE's own NPVs** is not made. It continues in the product backlog as *Give the generated trades their fixings, books and engines, and value them in a report*.
-   **The DQ trace, lineage, party scope and size screens** continue in the product backlog as *Trace a published value, and show a dataset's lineage, party and size*.
-   **The grid screens** were not taken up. Three stories in the product backlog hold them.
-   25 stories with 83 open tasks were carried to the product backlog at the close, under titles that name the work that remains.


# 📈 Sprint Charts


## PRs and Commits per Day

Dual-axis bar chart. PRs (left axis) and commits (right axis) per day. A high commits-to-PR ratio may indicate scope creep.

![prs_commits.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/doc/agile/versions/v0/sprint_31/prs_commits.png)


## Daily Line Churn

Lines added (green) and deleted (red) per day. Building work produces mostly additions; refactoring produces a mix.

![line_churn.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/doc/agile/versions/v0/sprint_31/line_churn.png)


## PR Cycle Time

Hours from PR open to merge, one dot per PR for every PR merged in the sprint, on a log scale, with the median and the upper quartile as lines. High dots indicate review bottlenecks.

![pr_cycle.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/doc/agile/versions/v0/sprint_31/pr_cycle.png)


## Cumulative Stories Done

Line chart tracking stories marked DONE during the sprint. Steady upward slope is healthy; plateauing signals a stall.

![stories_done.png](https://raw.githubusercontent.com/OreStudio/OreStudio/main/doc/agile/versions/v0/sprint_31/stories_done.png)


# 📊 Time Summary

-   **Total effort**: not tracked
-   **PRs merged**: 665 (since v0.0.30, 2026-11-24 to 2026-12-18). GitHub counts by merge time since the v0.0.30 tag's commit; main's first-parent history holds 663 merges since 2026-11-24.
-   **Sprint duration**: 2026-11-24 → 2026-12-18

---

*Next sprint: value the generated trades against ORE's own NPVs, finish the DQ trace and lineage screens, and hold the sprint to seven days.*
