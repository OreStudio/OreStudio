# -*- coding: utf-8 -*-
"""compass smoke — end-to-end checks against a running system.

A smoke check is the safety net the unit suites cannot be: it starts what the
product starts, provisions a tenant the way an operator does, and reads the
evidence the running services leave behind.

The ticks check is also the fastest way to see where the market data path stops
for a tenant. The path has stages, and the docs name them: the catalogue holds
the feeds and the items they carry, a route picks a feed and a subscription
grants the right, the supervisor turns the demand into per-adapter demands, the
adapter answers them, the ingest maps and checks and drops with a reason, the
delivery publishes once per feed, and the store keeps one point per stream. So
the check collects a measurement for each stage, prints them in that order, and
names the first stage that a feed does not reach.

A feed's expectation is its kind's, not one number for the whole install. The
synthetic feed naming scheme states that a latent volatility surface publishes
nothing, because the vendors quote it, and the market data model states that an
internal value never becomes a series, is never entitled and is never metered.
Counting such a feed's ids as failed deliveries is what this check used to do,
and it hid the tenant's real state behind a ratio. Here each feed is measured
against what its kind owes.

A derived feed that holds no point is not automatically failing: it may be
waiting for an input the store does not hold, and one absent external series is
not the tenant's fault. The source states why it kept nothing, so the check
reads every reason it stated and excuses the feed only when all of them are
absent inputs. One reason it does not recognise fails the feed, because one
excuse beside one fault is a fault. Such a feed is reported where a person looks
for it, above the layers, rather than counted as broken.
"""

import argparse
import re
import subprocess
import sys
import tempfile
import time
from dataclasses import dataclass, field
from pathlib import Path

# The bootstrap account the provisioning recipes use. It is a development
# password, not a secret: a fresh database has no other way in.
SUPER_ADMIN = "super_admin"
SUPER_ADMIN_EMAIL = "super_admin@localhost.com"
BOOTSTRAP_PASSWORD = "Secure-Password-123"
DEFAULT_TENANT = "acme_corporation"
DEFAULT_TENANT_NAME = "Acme Corporation"
DEFAULT_PROFILE = "acme_demo"

# The sessions that say what a feed is. A simulated vendor source runs its own
# generators; a derived source computes what the store already holds.
SIMULATED_SESSION = "synthetic-local"
DERIVED_SESSION = "derived-local"

# The source token the naming scheme reserves for a market no vendor publishes.
# Its feed is the internal value: nothing is delivered under it.
INTERNAL_SOURCE = "latent"

DEMAND_LINE = re.compile(
    r"Adapter '(?P<adapter>[^']+)' accepted (?P<accepted>\d+) and rejected "
    r"(?P<rejected>\d+) of (?P<demanded>\d+) id\(s\)")

# The ingest's heartbeat, one line per pass: the queue, the drops by kind, and
# what reached the store. It is the only place the loop states its counters.
# What a derived source states when it keeps nothing: the input it wanted, and
# why the store could not give it. It is the reason a feed is silent, said by
# the thing that would have filled it. The line states how many runs were left
# out and then each reason, so the count and the reasons can be compared.
DERIVED_SILENT_LINE = re.compile(
    r"The derived interest rate source '(?P<source>[^']+)': kept nothing"
    r".*?leaving out (?P<count>\d+):(?P<reasons>.*?); read ")

INGEST_LINE = re.compile(
    r"INGEST STATUS: queue=(?P<queue>\d+) dropped=(?P<dropped>\d+) "
    r"stale=(?P<stale>\d+) late_unpublished=(?P<late_unpublished>\d+) "
    r"store_unavailable=(?P<store_unavailable>\d+) ticks_stored=(?P<ticks_stored>\d+) "
    r"batches=(?P<batches>\d+)")


@dataclass
class demand:
    """One adapter's reply to the last demand set the supervisor sent it."""

    adapter: str
    accepted: int
    rejected: int
    demanded: int


@dataclass
class ingest:
    """The ingest loop's own counters, as its heartbeat states them."""

    queue: int = 0
    dropped: int = 0
    stale: int = 0
    late_unpublished: int = 0
    store_unavailable: int = 0
    ticks_stored: int = 0
    batches: int = 0


@dataclass
class feed:
    """One feed of the catalogue, measured against what its kind owes.

    The name carries the feed's source, the session says how the feed is served,
    and the counts say whether anything reached it: the items it states, the
    routes that name it, and the points stored against it. The journal is what
    the simulator says of the node of the same name, which is the only place an
    internal value states that it produces: such a value never becomes a series,
    so a point of it cannot be counted in the store.
    """

    name: str
    provider: str
    session: str
    items: int
    routes: int
    ticks: int
    last_tick: str = ""
    journal_events: int = 0
    journal_problems: int = 0
    journal_last: str = ""
    journal_message: str = ""
    instruments: int = 0
    instruments_is_provider: bool = False
    note: str = ""
    failures: list[str] = field(default_factory=list)

    @property
    def source(self) -> str:
        """The source token of a synthetic name, or an empty string.

        The naming scheme spells a synthetic feed as
        ``synthetic.<source>.<asset_class>.<instrument>.<subject>``, so the
        second token is who produces the feed.
        """
        parts = self.name.split(".")
        if len(parts) >= 2 and parts[0] == "synthetic":
            return parts[1]
        return ""

    @property
    def kind(self) -> str:
        """What the feed is, in the words the docs use for it."""
        if self.source == INTERNAL_SOURCE:
            return "internal"
        if self.session == DERIVED_SESSION:
            return "derived"
        if self.session == SIMULATED_SESSION:
            return "simulated"
        return "polled"

    @property
    def expectation(self) -> str:
        """What this feed owes the tenant, which is what the check measures."""
        if self.kind == "internal":
            return "produces, and delivers nothing"
        if self.kind in ("derived", "simulated"):
            return "must tick" if self.routes else "no party takes it"
        return "ticks on its schedule"

    @property
    def node_state(self) -> str:
        """What the simulator says of the node of this feed's name.

        Only a synthetic feed is a node of the feed graph; a vendor source and a
        derived source write no journal entry, so they answer "-" rather than
        claiming never to have started.
        """
        if not self.source:
            return "-"
        if not self.journal_events:
            return "no entry"
        if self.journal_problems:
            return "diagnostic"
        return "started"

    @property
    def blocked_on_an_absent_input(self) -> bool:
        """Whether every reason the source stated is an input the store does not hold.

        Every reason, not the first: a feed silent because its input is absent and
        silent again because a read failed is a broken feed, and excusing it on the
        first reason would hide the second. A feed that states no reason is not
        blocked: nothing has explained its silence.
        """
        return bool(self.failures) and all(absent_input(reason) for reason in self.failures)

    @property
    def verdict(self) -> str:
        """Whether the feed is doing what its expectation states."""
        if self.kind == "internal":
            # An internal value never becomes a series, so the store cannot
            # show it. What it does is stated by its node: it started, it was
            # stopped, or it raised a diagnostic that says why it produces
            # nothing. A point stored against it is the one thing that is
            # always wrong: nothing should be delivered under its name.
            if self.ticks:
                return f"internal feed ticked {self.ticks} time(s): it should deliver nothing"
            if self.node_state == "started":
                return f"internal: producing, started {self.journal_last[:19]}"
            if self.node_state == "diagnostic":
                return f"internal: produces nothing — {self.journal_message[:60]}"
            return "internal: no node ever started it, so it produces nothing"
        if self.ticks:
            return "ticking"
        if self.note:
            return f"produced nothing: {self.note}"
        if self.instruments_is_provider and not self.instruments:
            return "its provider states no vendor instrument, so nothing can be demanded"
        if self.expectation == "must tick":
            return "never ticked"
        if self.expectation == "no party takes it":
            return "not taken by any party"
        return "no point yet, which its schedule allows"



# The sentences a derived source states when its input is not in the store, as
# the sources write them. Two, because two are what the code produces: a term the
# store holds no series for, and a term whose series holds no history.
#
# This is the narrow part of the check and it is deliberately provisional. Until
# a feed declares the series it reads and the check asks the store whether that
# series holds a point, a sentence is all there is to go on, so the rule is built
# to fail closed: a reason it does not recognise is a reason nobody has explained,
# and an unexplained silence fails the gate as it always did. The rule can
# therefore under-excuse but never over-excuse.
ABSENT_INPUT_SENTENCES = (
    "the store holds no term fixing of",
    "holds no history",
)


def absent_input(reason: str) -> bool:
    """Whether one reason a source stated is an input the store does not hold."""
    lowered = reason.strip().lower()
    return bool(lowered) and any(sentence in lowered for sentence in ABSENT_INPUT_SENTENCES)


@dataclass
class layer:
    """One stage of the path, what it holds, and whether it is passing the flow."""

    name: str
    holds: str
    verdict: str


@dataclass
class report:
    """Everything the check measured, in the order the path runs."""

    tenant: str
    status: str = ""
    parties: int = 0
    subscriptions: int = 0
    display: int = 0
    non_display: int = 0
    routes: int = 0
    feeds: list[feed] = field(default_factory=list)
    demand: list[demand] = field(default_factory=list)
    ingest: ingest = field(default_factory=ingest)
    waited_seconds: int = 0
    log_file: str = ""

    def by_kind(self) -> dict[str, int]:
        """How many feeds of each kind the catalogue holds."""
        counts: dict[str, int] = {}
        for row in self.feeds:
            counts[row.kind] = counts.get(row.kind, 0) + 1
        return counts

    def silent_but_owed(self) -> list[feed]:
        """The feeds whose kind says a party must receive their points, and hold none."""
        return [row for row in self.feeds
                if row.expectation == "must tick" and row.ticks == 0]

    def must_tick(self) -> list[feed]:
        """The feeds that hold no point and have not explained why.

        A feed whose every stated reason is an absent input is not one of these:
        its silence has a cause, the cause is not the feed, and it is reported as
        waiting rather than as failing.
        """
        return [row for row in self.silent_but_owed()
                if not row.blocked_on_an_absent_input]

    def blocked_on_an_input(self) -> list[feed]:
        """The feeds that hold no point because every reason is an absent input."""
        return [row for row in self.silent_but_owed()
                if row.blocked_on_an_absent_input]

    def internal_routed(self) -> list[feed]:
        """The internal feeds a route names, which no party can ever receive."""
        return [row for row in self.feeds if row.kind == "internal" and row.routes]

    def layers(self) -> list[layer]:
        """The path, stage by stage, from what the run measured."""
        kinds = self.by_kind()
        named = ", ".join(f"{count} {kind}" for kind, count in sorted(kinds.items()))
        missing_provider = sum(1 for row in self.feeds if not row.provider)

        out = [
            layer("catalogue",
                  f"{len(self.feeds)} feed(s): {named or 'none'}; "
                  f"{missing_provider} without a provider",
                  "ok" if self.feeds and not missing_provider else "broken"),
        ]

        # The nodes are the simulator's own record of the feeds it runs. An
        # internal value has no other measurement: it never becomes a series, so
        # what it produces is read from the journal of its node.
        synthetic = [row for row in self.feeds if row.source]
        if synthetic:
            started = sum(1 for row in synthetic if row.node_state == "started")
            silent = sum(1 for row in synthetic if row.node_state == "no entry")
            problems = sum(1 for row in synthetic if row.node_state == "diagnostic")
            out.append(layer("nodes",
                             f"{len(synthetic)} synthetic node(s): {started} started, "
                             f"{silent} with no entry, {problems} with a diagnostic",
                             "ok" if started and not problems else "partial"))

        out += [
            layer("entitlement",
                  f"{self.routes} route(s), {self.subscriptions} subscription(s) "
                  f"({self.display} display, {self.non_display} non-display)",
                  "ok" if self.routes and self.subscriptions else "broken"),
        ]

        demanded = sum(line.demanded for line in self.demand)
        accepted = sum(line.accepted for line in self.demand)
        rejected = sum(line.rejected for line in self.demand)
        if not self.demand:
            # The log read is bounded, so an empty answer means the line is not
            # in it: nothing here proves the supervisor sent nothing.
            out.append(layer("demand",
                             "no demand line in the log read, so this stage is unknown",
                             "not measured"))
            out.append(layer("adapter", "nothing was asked of an adapter", "not measured"))
        else:
            out.append(layer("demand",
                             f"{len(self.demand)} adapter(s) answered, "
                             f"{demanded} id(s) demanded",
                             "ok" if demanded else "broken"))
            out.append(layer("adapter",
                             f"{accepted} id(s) accepted, {rejected} rejected "
                             f"of {demanded}",
                             "ok" if not rejected else "partial"))

        dropped = self.ingest.dropped
        out.append(layer("ingest",
                         f"queue {self.ingest.queue}, dropped {dropped} "
                         f"(stale {self.ingest.stale}, "
                         f"late {self.ingest.late_unpublished}), "
                         f"store unavailable {self.ingest.store_unavailable}",
                         "ok" if not dropped and not self.ingest.store_unavailable
                         else "partial"))

        ticked = [row for row in self.feeds if row.ticks]
        total = sum(row.ticks for row in self.feeds)
        out.append(layer("delivery",
                         f"{total} tick(s) over {len(ticked)} feed(s)",
                         "ok" if total else "broken"))
        out.append(layer("store",
                         f"{self.ingest.ticks_stored} point(s) in the last batch, "
                         f"{self.ingest.batches} batch(es), "
                         f"{len(ticked)} feed(s) with a point",
                         "ok" if ticked else "broken"))
        out.append(layer("read",
                         "not measured: ask list_watchable_feeds for the party",
                         "not measured"))
        return out


def parse_demand(text: str) -> list[demand]:
    """The demand replies in @p text, oldest first.

    The supervisor logs one line for each reply it accepts, so the last line
    of an adapter is the state that matters. The parser is deliberately
    forgiving: a log holds every run's lines, and a line from another shape
    must not fail the check.
    """
    found = []
    for match in DEMAND_LINE.finditer(text):
        found.append(demand(
            adapter=match.group("adapter"),
            accepted=int(match.group("accepted")),
            rejected=int(match.group("rejected")),
            demanded=int(match.group("demanded")),
        ))
    return found


def latest_demand(lines: list[demand]) -> list[demand]:
    """Keep the last reply of each adapter."""
    latest: dict[str, demand] = {}
    for line in lines:
        latest[line.adapter] = line
    return [latest[key] for key in sorted(latest)]


def source_reasons(text: str) -> dict[str, list[str]]:
    """Every reason each derived source stated for keeping nothing, by its name.

    The count and the reasons are compared: a line whose count does not match
    the reasons it lists is not understood, so it yields no reasons at all,
    which makes the silence unexplained rather than excused.
    """
    found: dict[str, list[str]] = {}
    for match in DERIVED_SILENT_LINE.finditer(text):
        claimed = int(match.group("count"))
        reasons = [reason.strip() for reason in match.group("reasons").split(" |")]
        if claimed != len(reasons) or not all(reasons):
            found[match.group("source")] = []
            continue
        found[match.group("source")] = reasons
    return found


def parse_ingest(text: str) -> ingest:
    """The last heartbeat in @p text, or an all-zero one when it holds none.

    The counters are cumulative since the service started, so the last line is
    the run's state and an earlier one would read as a quieter system.
    """
    found = list(INGEST_LINE.finditer(text))
    if not found:
        return ingest()
    match = found[-1]
    return ingest(
        queue=int(match.group("queue")),
        dropped=int(match.group("dropped")),
        stale=int(match.group("stale")),
        late_unpublished=int(match.group("late_unpublished")),
        store_unavailable=int(match.group("store_unavailable")),
        ticks_stored=int(match.group("ticks_stored")),
        batches=int(match.group("batches")),
    )


def evaluate(rep: report) -> list[str]:
    """The reasons the system is not doing what the catalogue promises.

    The order follows the path, because a failure early on explains every later
    one. A feed whose kind says it publishes nothing never produces a reason;
    a route that names such a feed does, because no party can ever receive it.
    """
    reasons = []
    if not rep.subscriptions:
        reasons.append(f"tenant '{rep.tenant}' holds no subscription, so no party "
                       f"holds the right to any feed")
    if not rep.routes:
        reasons.append(f"tenant '{rep.tenant}' holds no route, so no feed serves its parties")

    if not rep.demand:
        reasons.append("no demand line was found in the market data log, so the demand "
                       "stage is unproven: the supervisor sent nothing, or the log was "
                       "not read")
    elif not any(line.demanded for line in rep.demand):
        reasons.append("every demand set was empty: no party's ids reached an adapter")

    routed = rep.internal_routed()
    if routed:
        routes = sum(row.routes for row in routed)
        reasons.append(
            f"{routes} route(s) name {len(routed)} internal feed(s): a value no vendor "
            f"publishes never becomes a series, so no party can receive it "
            f"(first: '{routed[0].name}')")

    # An internal value is measured by its node, not by the store: it is
    # producing, or it says why it is not.
    silent = [row for row in rep.feeds
              if row.kind == "internal" and row.node_state == "no entry"]
    if silent:
        names = ", ".join(row.name.split(".")[-1] for row in silent[:4])
        reasons.append(
            f"{len(silent)} internal feed(s) produce nothing: no node of their name ever "
            f"started (first: {names})")

    for row in [row for row in rep.feeds
                if row.kind == "internal" and row.node_state == "diagnostic"][:3]:
        reasons.append(
            f"the internal feed '{row.name}' produces nothing: {row.journal_message[:90]}")

    never = rep.must_tick()
    for row in never[:6]:
        said = f" Its source states: {row.note}." if row.note else ""
        reasons.append(
            f"the {row.kind} feed '{row.name}' carries {row.items} item(s), is named by "
            f"{row.routes} route(s), and holds no point.{said}")
    if len(never) > 6:
        reasons.append(f"and {len(never) - 6} more feed(s) that must tick hold no point")

    if rep.ingest.dropped:
        reasons.append(f"the ingest dropped {rep.ingest.dropped} tick(s): stale "
                       f"{rep.ingest.stale}, late and unpublished "
                       f"{rep.ingest.late_unpublished}")
    if rep.ingest.store_unavailable:
        reasons.append(f"the store was unavailable {rep.ingest.store_unavailable} time(s), "
                       f"so some delivered tick(s) are not in the history")

    if not any(row.ticks for row in rep.feeds):
        reasons.append(f"no point arrived within {rep.waited_seconds}s")
    future = [row for row in rep.feeds if row.last_tick.startswith("9999")]
    if future:
        reasons.append(f"{len(future)} feed(s) hold a point dated in the future")
    return reasons


def render(rep: report) -> str:
    """The report, in the order a person reads the path."""
    lines = [f"ticks report — tenant '{rep.tenant}'", ""]

    lines.append("THE TENANT")
    lines.append(f"  status {rep.status or 'unknown'} · {rep.parties} party(ies) · "
                 f"{rep.subscriptions} subscription(s) (display {rep.display}, "
                 f"non-display {rep.non_display}) · {rep.routes} route(s)")
    lines.append("")

    lines.append("THE CATALOGUE — the feeds, and what each one owes")
    header = ("  {:<46} {:<12} {:<16} {:>6} {:>7} {:>7}  {:<10} {:<10} {}".format(
        "feed", "provider", "session", "items", "routes", "ticks", "kind", "node", "verdict"))
    lines.append(header)
    for row in rep.feeds:
        lines.append("  {:<46} {:<12} {:<16} {:>6} {:>7} {:>7}  {:<10} {:<10} {}".format(
            row.name[:46], row.provider[:12], row.session[:16], row.items,
            row.routes, row.ticks, row.kind, row.node_state, row.verdict))
    lines.append("")

    internal = [row for row in rep.feeds if row.kind == "internal"]
    if internal:
        lines.append("THE INTERNAL VALUES — what the simulator produces and no party may hold")
        for row in internal:
            state = row.node_state
            detail = (row.journal_message or "").strip()
            line = (f"  {row.name:<46} {row.provider:<12} node {state:<10} "
                    f"{row.journal_last[:19]:<19} {detail[:60]}")
            lines.append(line.rstrip())
        lines.append("")

    waiting = rep.blocked_on_an_input()
    if waiting:
        lines.append("WAITING ON AN INPUT — no point, and the source says why")
        for row in waiting:
            lines.append(f"  {row.name:<46} {row.provider:<12} {row.note[:80]}")
        lines.append("")

    lines.append("THE LAYERS — the path, stage by stage")
    for stage in rep.layers():
        lines.append(f"  {stage.name:<13} {stage.verdict:<12} {stage.holds}")
    lines.append("")

    reasons = evaluate(rep)
    if reasons:
        lines.append("WHAT IS NOT WORKING, in the order to look")
        for index, reason in enumerate(reasons, start=1):
            lines.append(f"  {index}. {reason}")
    else:
        lines.append("WHAT IS NOT WORKING")
        lines.append("  nothing: every feed of the tenant is doing what its kind states")

    if rep.log_file:
        lines.append("")
        lines.append(f"evidence      : {rep.log_file}")
    return "\n".join(lines)


def _run(argv: list[str], root: Path, timeout: int | None = None,
         quiet: bool = False) -> subprocess.CompletedProcess:
    """Run one command from the project root, with its output shown.

    A command a poll repeats is run quietly: a report is read once, and a page
    of identical queries would bury it.
    """
    if not quiet:
        print("$ " + " ".join(argv), flush=True)
    return subprocess.run(argv, cwd=str(root), text=True, capture_output=True, timeout=timeout)


def _sql(root: Path, query: str, separator: str | None = None,
         quiet: bool = False) -> str:
    """One scalar row from the database, through the project's own psql path."""
    argv = ["./compass.sh", "sql", "--", "-t", "-A"]
    if separator:
        argv += ["-F", separator]
    argv += ["-c", query]
    result = _run(argv, root, timeout=120, quiet=quiet)
    if result.returncode != 0:
        raise RuntimeError(result.stderr.strip() or "psql failed")
    return result.stdout.strip()


def _tenant_summary(root: Path, tenant: str) -> tuple[int, int, int, int]:
    """The tenant's parties, subscriptions, and the two rights it holds.

    A subscription states the display right and the non-display right apart,
    because a vendor licenses the two uses apart.
    """
    row = _sql(root, (
        "select count(distinct s.party_id), count(*), "
        "count(*) filter (where s.display), count(*) filter (where s.non_display) "
        "from ores_marketdata_subscriptions_tbl s "
        "join ores_iam_tenants_tbl t on t.id = s.tenant_id "
        f"where t.code = '{tenant}' "
        "and s.valid_to = ores_utility_infinity_timestamp_fn()"))
    parts = row.split("|")
    if len(parts) != 4:
        raise RuntimeError(f"unexpected tenant query output: {row!r}")
    return tuple(int(part or 0) for part in parts)  # type: ignore[return-value]


def _route_count(root: Path, tenant: str) -> int:
    """How many routes the tenant's parties hold."""
    return int(_sql(root, (
        "select count(*) from ores_marketdata_routes_tbl r "
        "join ores_iam_tenants_tbl t on t.id = r.tenant_id "
        f"where t.code = '{tenant}' "
        "and r.valid_to = ores_utility_infinity_timestamp_fn()")) or 0)


def _feed_rows(root: Path, tenant: str) -> list[feed]:
    """Every feed of the catalogue, with the items, the routes and the points it holds.

    The routes counted are the tenant's, because a feed of the system tenant is
    reached by a tenant's route. A tick carries no tenant, so the points of a
    feed are the points of the feed.

    The journal is what the simulator's feed graph says of the node of the same
    name. It is the only measurement an internal value has, because such a value
    never becomes a series: its node states that it started, or that it produces
    nothing and why.
    """
    rows = _sql(root, (
        "select f.name, f.publisher_code, f.session_code, "
        "coalesce(sc.n, 0), coalesce(rt.n, 0), coalesce(tk.n, 0), "
        "coalesce(tk.last, ''), coalesce(jl.n, 0), coalesce(jl.problems, 0), "
        "coalesce(jl.last::text, ''), coalesce(jl.message, ''), "
        "coalesce(vi.n, 0) "
        "from ores_marketdata_feeds_tbl f "
        "left join (select feed_id, count(*) n from ores_marketdata_feed_scopes_tbl "
        "           where valid_to = ores_utility_infinity_timestamp_fn() "
        "           group by 1) sc on sc.feed_id = f.id "
        "left join (select r.feed_id, count(*) n from ores_marketdata_routes_tbl r "
        "           join ores_iam_tenants_tbl t on t.id = r.tenant_id "
        f"           where t.code = '{tenant}' "
        "           and r.valid_to = ores_utility_infinity_timestamp_fn() "
        "           group by 1) rt on rt.feed_id = f.id "
        "left join (select feed_id, count(*) n, max(ts)::text last "
        "           from ores_marketdata_ticks_tbl group by 1) tk on tk.feed_id = f.id "
        "left join (select tag, count(*) n, "
        "           count(*) filter (where level <> 'info') problems, "
        "           max(timestamp) last, "
        "           (array_agg(message order by timestamp desc))[1] message "
        "           from ores_telemetry_logs_tbl "
        "           where component = 'ores.synthetic.feed_graph' "
        "           group by tag) jl on jl.tag = f.name "
        "left join (select provider_code, count(*) n "
        "           from ores_marketdata_market_data_vendor_instruments_tbl "
        "           where valid_to = ores_utility_infinity_timestamp_fn() "
        "           group by 1) vi on vi.provider_code = f.publisher_code "
        "where f.valid_to = ores_utility_infinity_timestamp_fn() "
        "order by f.name"), separator="|", quiet=True)
    out = []
    for line in rows.splitlines():
        parts = line.split("|")
        if len(parts) != 12:
            continue
        out.append(feed(name=parts[0], provider=parts[1], session=parts[2],
                        items=int(parts[3] or 0), routes=int(parts[4] or 0),
                        ticks=int(parts[5] or 0), last_tick=parts[6],
                        journal_events=int(parts[7] or 0),
                        journal_problems=int(parts[8] or 0),
                        journal_last=parts[9], journal_message=parts[10],
                        instruments=int(parts[11] or 0),
                        instruments_is_provider=f"synthetic" in parts[2]))
    # What the tenant takes leads, then what delivers. A report is read from the
    # top, and a feed no party takes says nothing about the tenant's path.
    out.sort(key=lambda row: (not row.routes, -row.ticks, row.name))
    return out



# The services whose logs hold what a feed said about its own silence. The
# ingest, the store and the vendor adapters state it in the marketdata service;
# a derived source states it in the synthetic service, because that is the
# process that runs it. Reading only the first is why a derived feed that had
# explained itself still looked unexplained.
SILENCE_SERVICES = ("ores.marketdata.service", "ores.synthetic.service")


def _log_files(root: Path, env: dict) -> list[Path]:
    """The log of each replica of each service that states a feed's silence."""
    preset = env.get("ORES_PRESET", "")
    log_dir = root / "build" / "output" / preset / "publish" / "log"
    found: list[Path] = []
    for service in SILENCE_SERVICES:
        found.extend(sorted(log_dir.glob(f"{service}.*.log")))
    return found


def _service_units(env: dict) -> list[str]:
    """The systemd units that state a feed's silence in this checkout.

    Each worktree names its units after its label, so the journal of this
    environment is the only one the check may read.
    """
    label = env.get("ORES_CHECKOUT_LABEL", "")
    return [f"{service}-{label}.service" for service in SILENCE_SERVICES]


def _service_text(root: Path, env: dict, start_epoch: float) -> str:
    """What each service that states a feed's silence wrote since @p start_epoch.

    Services write a file only when the launcher asks them to; under systemd
    they write to the journal. The check reads whichever holds the run it
    started, so it works in both shapes.
    """
    parts = [path.read_text(errors="replace") for path in _log_files(root, env)]
    since = time.strftime("%Y-%m-%d %H:%M:%S", time.localtime(start_epoch))
    # A run that measures a tenant another run built reads the whole log, so
    # the read is bounded by lines rather than by a start it does not have.
    for unit in _service_units(env):
        result = _run(["journalctl", "--user", "-u", unit,
                       "--since", since, "-n", "4000", "--no-pager", "-o", "cat"], root,
                      timeout=120, quiet=True)
        if result.returncode == 0:
            parts.append(result.stdout)
    return "\n".join(parts)


def _tenant_status(root: Path, tenant: str) -> str:
    """The tenant's status, or an empty string when the tenant does not exist."""
    return _sql(root, (
        "select status from ores_iam_tenants_tbl "
        f"where code = '{tenant}' and valid_to = ores_utility_infinity_timestamp_fn()"))


def _provision(root: Path, tenant: str, tenant_name: str, profile: str,
               password: str, super_email: str,
               bootstrapped: bool = False) -> subprocess.CompletedProcess:
    """Provision @p tenant the way the recipe does, without the compute packages.

    The recipe's own script also publishes the vendored ORE engine packages.
    A ticks check does not need a compute package, so it runs the provisioning
    step alone and keeps the check to the path it measures.

    Two systems have two first steps. A database the wizard has not touched is
    bootstrapped, and `bootstrap setup` refuses to run while a session is open,
    so that one starts logged out. A system that is already bootstrapped
    provisions a tenant as its own administrator, which needs a session, so that
    one signs in as the super administrator.
    """
    if bootstrapped:
        script = (
            "connect $ORES_NATS_URL\n"
            f"provision tenant --tenant-admin-password {password} "
            f"--tenant-code {tenant} --tenant-name \"{tenant_name}\" "
            f"--tenant-hostname {tenant} --profile {profile}\n")
        argv = ["./compass.sh", "shell", "-u", SUPER_ADMIN, "-p", password, "-l"]
    else:
        script = (
            "connect $ORES_NATS_URL\n"
            f"bootstrap setup {SUPER_ADMIN} {password} {super_email} "
            f"--tenant-admin-password {password} "
            f"--tenant-code {tenant} --tenant-name \"{tenant_name}\" "
            f"--tenant-hostname {tenant} --profile {profile}\n"
            "logout\n")
        argv = ["./compass.sh", "shell", "--no-login", "-l"]
    with tempfile.NamedTemporaryFile("w", suffix=".ores", delete=False) as handle:
        handle.write(script)
        path = handle.name
    try:
        return _run([*argv, path], root)
    finally:
        Path(path).unlink(missing_ok=True)


def _wait_evidence(root: Path, tenant: str, env: dict, start_epoch: float,
                   timeout: int) -> tuple[list[feed], list[demand], ingest, int]:
    """Poll until a point lands and a demand set carries ids.

    A tick can land before the supervisor's next demand refresh, and a demand
    with no ids means no route reached the adapter. The check waits for both,
    so a healthy system is not failed for being a minute early. A system that
    never reaches both is measured as it stands, which is what the report needs.
    """
    deadline = time.monotonic() + timeout
    rows: list[feed] = []
    lines: list[demand] = []
    counters = ingest()
    waited = 0
    while True:
        waited = int(timeout - max(deadline - time.monotonic(), 0))
        rows = _feed_rows(root, tenant)
        text = _service_text(root, env, start_epoch)
        lines = latest_demand(parse_demand(text))
        counters = parse_ingest(text)
        # A point is what the report is about, so a system that is already
        # ticking is measured as it stands. A demand line is worth waiting for
        # only while there is no point to explain.
        if any(row.ticks for row in rows):
            return rows, lines, counters, waited
        if time.monotonic() >= deadline:
            return rows, lines, counters, timeout
        time.sleep(5)


def ticks(args, root: Path, env_file: Path | None = None) -> int:
    """compass smoke ticks — provision a tenant and report the path it takes."""
    import compass_db
    import compass_services

    env = compass_db.load_env(root, env_file)
    tenant = args.tenant_code
    # A run that provisions reads its own lines; a run that measures a tenant
    # another run built reads the whole log, because the demand it explains was
    # sent then.
    start_epoch = 0.0 if args.skip_provision else time.time()

    if args.fresh:
        # A live service holds connections to the database the recreate drops.
        # Stop them first, or the provisioning meets a service that lost its
        # store halfway through. The pooler and the bus stay up: the recreate
        # terminates the pooler's server connections itself.
        _run(["./compass.sh", "services", "stop", "--keep-infra"], root)
        # A connection can outlive the stop by a moment, so the recreate
        # retries: the drop is refused while one is open.
        for attempt in range(3):
            result = _run(["./compass.sh", "db", "recreate", "-y", "-k"], root)
            if result.returncode == 0:
                break
            if attempt == 2:
                print(result.stdout, file=sys.stderr)
                print(result.stderr, file=sys.stderr)
                return 1
            time.sleep(10)

        # A recreate leaves every service role without a password: the
        # environment file no longer carries one, and the run that invents them
        # is this one. Without it the fleet starts against roles it cannot
        # authenticate as, which reads as a pooler or a service fault.
        result = _run(["./compass.sh", "vault", "provision"], root)
        if result.returncode != 0:
            print(result.stdout, file=sys.stderr)
            print(result.stderr, file=sys.stderr)
            print("error: the deployment's secrets were not provisioned, so the "
                  "fleet has no password to start with", file=sys.stderr)
            return 1
        args.start_services = True

    if args.start_services:
        result = _run(["./compass.sh", "services", "start"], root)
        if result.returncode != 0:
            print(result.stdout, file=sys.stderr)
            print(result.stderr, file=sys.stderr)
            return 1
        if not _wait_for_service(root, "ores.marketdata.service", args.startup_timeout):
            print("error: the marketdata service did not start", file=sys.stderr)
            return 1

    if not args.skip_provision:
        status = _tenant_status(root, tenant)
        if status == "active":
            # A tenant that is already built is what this check wants; building
            # it again would be a different check, and its provisioning refuses
            # a code that exists rather than resuming it.
            print(f"tenant '{tenant}' is already active; checking the ticks it receives")
        else:
            bootstrapped = not bool(compass_db.bootstrap_mode(env))
            result = _provision(root, tenant, args.tenant_name, args.profile,
                                args.bootstrap_password, args.super_admin_email,
                                bootstrapped=bootstrapped)
            if result.returncode != 0:
                print(result.stdout)
                print(result.stderr, file=sys.stderr)
                print("error: the provisioning step failed", file=sys.stderr)
                return 1

    parties, subs, display, non_display = _tenant_summary(root, tenant)
    routes = _route_count(root, tenant)
    rows, lines, counters, waited = _wait_evidence(
        root, tenant, env, start_epoch, args.timeout)

    reasons_by_source = source_reasons(_service_text(root, env, start_epoch))
    for row in rows:
        if not row.ticks and row.name in reasons_by_source:
            row.failures = reasons_by_source[row.name]
            row.note = "; ".join(row.failures)

    rep = report(
        tenant=tenant,
        status=_tenant_status(root, tenant),
        parties=parties,
        subscriptions=subs,
        display=display,
        non_display=non_display,
        routes=routes,
        feeds=rows,
        demand=lines,
        ingest=counters,
        waited_seconds=waited,
        log_file=", ".join(str(path) for path in _log_files(root, env)),
    )
    print(render(rep))

    # The rest of the gate needs NATS and the pooler up and the services down:
    # the suites share the bus with a live service. Stop the services this
    # check started unless the caller means to keep them.
    if args.start_services and not args.leave_running:
        _run(["./compass.sh", "services", "stop", "--keep-infra"], root)

    reasons = evaluate(rep)
    if reasons:
        print(f"❌ ticks smoke failed: {len(reasons)} reason(s); the report above "
              f"names each one and its layer", file=sys.stderr)
        for reason in reasons[:3]:
            print(f"   - {reason}", file=sys.stderr)
        return 1
    print("✅ ticks smoke passed")
    return 0


def _wait_for_service(root: Path, name: str, timeout: int) -> bool:
    """Wait until @p name reports running, so the provisioning meets a live service."""
    import compass_services
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        status = _run(["./compass.sh", "services", "status", name], root, timeout=60)
        # The table row starts with the state and then the unit name; the footer
        # counts every state, so matching on the word alone would never pass.
        if re.search(r"^\s*running\s+" + re.escape(name), status.stdout, re.MULTILINE):
            return True
        time.sleep(3)
    return False


def run(argv: list[str], project_root: Path, env_file: Path | None = None) -> int:
    parser = argparse.ArgumentParser(prog="compass smoke")
    sub = parser.add_subparsers(dest="subcmd", required=True)
    ticks_p = sub.add_parser(
        "ticks",
        help="Provision a non-system tenant and report the path its ticks take. "
             "Needs a database and the services; --fresh recreates the database "
             "and starts them.")
    ticks_p.add_argument("--fresh", action="store_true",
                         help="Recreate the database first (destructive) and start the services")
    ticks_p.add_argument("--start-services", action="store_true",
                         help="Start the services if they are stopped")
    ticks_p.add_argument("--skip-provision", action="store_true",
                         help="Use the tenant already in the database")
    ticks_p.add_argument("--tenant-code", default=DEFAULT_TENANT,
                         help=f"Tenant code to provision and watch (default: {DEFAULT_TENANT})")
    ticks_p.add_argument("--tenant-name", default=DEFAULT_TENANT_NAME,
                         help="Tenant display name")
    ticks_p.add_argument("--profile", default=DEFAULT_PROFILE,
                         help=f"Provisioning profile (default: {DEFAULT_PROFILE})")
    ticks_p.add_argument("--bootstrap-password", default=BOOTSTRAP_PASSWORD,
                         help="The bootstrap super administrator password")
    ticks_p.add_argument("--super-admin-email", default=SUPER_ADMIN_EMAIL,
                         help="The bootstrap super administrator email")
    ticks_p.add_argument("--leave-running", action="store_true",
                         help="Keep the services running after the check")
    ticks_p.add_argument("--timeout", type=int, default=420,
                         help="Seconds to wait for the first tick (default: 420)")
    ticks_p.add_argument("--startup-timeout", type=int, default=180,
                         help="Seconds to wait for the marketdata service (default: 180)")

    args = parser.parse_args(argv)
    if args.subcmd == "ticks":
        return ticks(args, project_root, env_file)
    return 2
