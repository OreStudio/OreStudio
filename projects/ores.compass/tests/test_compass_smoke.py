"""Tests for the ticks smoke check's report and verdict.

The check needs a database and every service, so the part that decides is kept
pure: these tests feed it what a run would collect and assert what it says. Two
cases matter most. A tenant whose routes never reached an adapter is the
2026-10-23 defect, and a latent surface is an internal value: it produces, and
it delivers nothing, so the store can never show it and only its node can.
"""

import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent.parent / "src"))

import compass_smoke
from compass_smoke import (
    demand,
    evaluate,
    feed,
    ingest,
    latest_demand,
    parse_demand,
    parse_ingest,
    render,
    report,
)


def ticking(name="bloomberg-a", provider="bloomberg", session="synthetic-local",
            routes=5, ticks=100, **kwargs):
    """A feed that a party takes and that delivers."""
    return feed(name=name, provider=provider, session=session, items=0,
                routes=routes, ticks=ticks, **kwargs)


def latent(name="synthetic.latent.fx.fx_vol_surface.audusd", routes=5, ticks=0,
           events=1, problems=0, message="Started: the market data service demands it",
           **kwargs):
    """An internal value, whose node is what says whether it produces."""
    return feed(name=name, provider="orestudio", session="synthetic-local", items=0,
                routes=routes, ticks=ticks, journal_events=events,
                journal_problems=problems, journal_message=message,
                journal_last="2026-12-02 19:32:36.145+00", **kwargs)


def healthy():
    """The report of a system that ticks and whose internal values produce."""
    return report(
        tenant="acme_corporation",
        status="active",
        parties=2,
        subscriptions=4,
        display=4,
        non_display=4,
        routes=5,
        feeds=[ticking(), latent(routes=0)],
        demand=[demand("bloomberg-a", 52, 0, 52)],
        ingest=ingest(queue=0, dropped=0, ticks_stored=52, batches=4),
        waited_seconds=30,
    )


def test_a_healthy_system_passes():
    assert evaluate(healthy()) == []


def test_the_supervisor_line_is_read():
    text = (
        "2026-10-24 10:00:00 [info] Adapter 'ore-simulated' accepted 52 and rejected 0 of 52 id(s)\n"
        "2026-10-24 10:00:01 [info] Adapter 'bloomberg-b' accepted 3 and rejected 2 of 5 id(s)\n")

    lines = parse_demand(text)

    assert [(x.adapter, x.accepted, x.rejected, x.demanded) for x in lines] == [
        ("ore-simulated", 52, 0, 52),
        ("bloomberg-b", 3, 2, 5),
    ]


def test_the_last_reply_of_an_adapter_is_the_one_that_counts():
    text = (
        "Adapter 'ore-simulated' accepted 0 and rejected 0 of 0 id(s)\n"
        "Adapter 'ore-simulated' accepted 52 and rejected 0 of 52 id(s)\n")

    latest = latest_demand(parse_demand(text))

    assert len(latest) == 1
    assert latest[0].accepted == 52


def test_a_text_with_no_demand_line_yields_no_demand():
    assert parse_demand("nothing to see") == []


def test_no_demand_fails_as_the_route_defect_did():
    """The 2026-10-23 defect: routes invisible, so the supervisor sent nothing."""
    rep = healthy()
    rep.demand = []

    reasons = evaluate(rep)

    assert any("no demand line was found" in reason for reason in reasons)


def test_an_empty_demand_fails():
    rep = healthy()
    rep.demand = [demand("ore-simulated", 0, 0, 0)]

    reasons = evaluate(rep)

    assert any("empty" in reason for reason in reasons)


def test_a_tenant_with_no_route_fails_before_the_tick_check():
    rep = healthy()
    rep.routes = 0
    rep.feeds = [ticking(routes=0, ticks=0)]

    reasons = evaluate(rep)

    assert reasons[0].startswith("tenant 'acme_corporation' holds no route")


def test_a_feed_that_must_tick_and_holds_no_point_fails():
    rep = healthy()
    rep.feeds = [feed(name="derived-ir-vol", provider="orestudio",
                      session="derived-local", items=180, routes=5, ticks=0)]

    reasons = evaluate(rep)

    assert any("'derived-ir-vol'" in reason and "holds no point" in reason
               for reason in reasons)


def test_no_point_anywhere_fails():
    rep = healthy()
    rep.feeds = [ticking(ticks=0)]

    reasons = evaluate(rep)

    assert any("no point arrived within 30s" in reason for reason in reasons)


def test_an_internal_feed_that_started_produces_and_is_not_a_reason():
    """The point of the internal kind: it owes no tick, so it cannot fail for want of one."""
    row = latent(routes=0)

    assert row.verdict.startswith("internal: producing")
    assert row.expectation == "produces, and delivers nothing"


def test_an_internal_feed_whose_node_never_started_produces_nothing():
    rep = healthy()
    rep.feeds = [ticking(), latent(routes=0, events=0, problems=0, message="")]

    reasons = evaluate(rep)

    assert any("produce nothing" in reason and "ever started" in reason
               for reason in reasons)


def test_an_internal_feed_with_a_diagnostic_states_why_it_produces_nothing():
    rep = healthy()
    rep.feeds = [ticking(), latent(routes=0, problems=1,
                                   message="Starved: its spot (bloomberg) does not run")]

    reasons = evaluate(rep)

    assert any("Starved: its spot (bloomberg) does not run" in reason
               for reason in reasons)


def test_a_route_that_names_an_internal_feed_is_a_reason():
    rep = healthy()
    rep.feeds = [ticking(), latent(routes=5)]

    reasons = evaluate(rep)

    assert any("5 route(s) name 1 internal feed(s)" in reason for reason in reasons)


def test_an_internal_feed_that_ticks_is_named_as_wrong():
    row = latent(routes=0, ticks=12)

    assert "should deliver nothing" in row.verdict


def test_the_ingest_heartbeat_is_read_and_the_last_one_wins():
    text = (
        "INGEST STATUS: queue=4 dropped=0 stale=0 late_unpublished=0 store_unavailable=0 "
        "ticks_stored=10 batches=1\n"
        "INGEST STATUS: queue=0 dropped=3 stale=2 late_unpublished=1 store_unavailable=1 "
        "ticks_stored=509 batches=17\n")

    counters = parse_ingest(text)

    assert (counters.queue, counters.dropped, counters.stale) == (0, 3, 2)
    assert (counters.ticks_stored, counters.batches) == (509, 17)


def test_a_text_with_no_heartbeat_reads_as_zero():
    assert parse_ingest("nothing to see") == ingest()


def test_dropped_ticks_and_an_unavailable_store_are_reasons():
    rep = healthy()
    rep.ingest = ingest(dropped=3, stale=2, late_unpublished=1, store_unavailable=1)

    reasons = evaluate(rep)

    assert any("dropped 3 tick(s)" in reason for reason in reasons)
    assert any("store was unavailable 1 time(s)" in reason for reason in reasons)


def test_the_report_names_the_layers_in_the_order_of_the_path():
    rep = healthy()

    names = [stage.name for stage in rep.layers()]

    assert names[:3] == ["catalogue", "nodes", "entitlement"]
    assert names[-1] == "read"


def test_the_report_shows_the_internal_values_and_their_nodes():
    text = render(healthy())

    assert "THE INTERNAL VALUES" in text
    assert "synthetic.latent.fx.fx_vol_surface.audusd" in text
    assert "node started" in text


def test_the_report_says_when_nothing_is_wrong():
    text = render(healthy())

    assert "every feed of the tenant is doing what its kind states" in text


def test_a_derived_source_states_every_reason_it_kept_nothing():
    text = ("The derived interest rate source 'derived-ir-vol': kept nothing in 0.0s, over "
            "0 day(s) already held, leaving out 1: USD: the store holds no term fixing of USD; "
            "read 0 series, 0 point(s)\n")

    assert compass_smoke.source_reasons(text) == {
        "derived-ir-vol": ["USD: the store holds no term fixing of USD"]}


def test_the_parse_reads_every_reason_the_source_states():
    text = ("The derived interest rate source 'derived-ir-vol': kept nothing in 0.1s, over "
            "0 day(s) already held, leaving out 2: USD: the store holds no term fixing of USD | "
            "GBP: the term 1Y holds no history; read 4 series, 0 point(s)\n")

    assert compass_smoke.source_reasons(text) == {
        "derived-ir-vol": ["USD: the store holds no term fixing of USD",
                           "GBP: the term 1Y holds no history"]}


def test_a_line_whose_count_does_not_match_its_reasons_excuses_nothing():
    """A line the check cannot account for is a silence nobody explained."""
    text = ("The derived interest rate source 'derived-ir-vol': kept nothing in 0.1s, over "
            "0 day(s) already held, leaving out 3: USD: the store holds no term fixing of USD; "
            "read 4 series, 0 point(s)\n")

    assert compass_smoke.source_reasons(text) == {"derived-ir-vol": []}


def test_a_line_with_no_count_is_not_read_as_a_reason():
    text = ("The derived interest rate source 'derived-ir-vol': kept nothing in 0.1s, over "
            "0 day(s) already held; read 4 series, 0 point(s)\n")

    assert compass_smoke.source_reasons(text) == {}


def test_a_silent_feed_carries_the_reason_its_source_states():
    row = feed(name="derived-ir-vol", provider="orestudio", session="derived-local",
               items=180, routes=8, ticks=0,
               note="USD: the store holds no term fixing of USD")

    assert row.verdict == "produced nothing: USD: the store holds no term fixing of USD"


def service_text_from(tmp_path, monkeypatch, files):
    """What the check reads when the journal is empty and @p files are on disk."""
    log_dir = tmp_path / "build" / "output" / "p" / "publish" / "log"
    log_dir.mkdir(parents=True)
    for name, text in files.items():
        (log_dir / name).write_text(text)

    class no_journal:
        returncode = 1
        stdout = ""

    monkeypatch.setattr(compass_smoke, "_run", lambda *a, **k: no_journal())
    env = {"ORES_PRESET": "p", "ORES_CHECKOUT_LABEL": "x"}
    return compass_smoke._service_text(tmp_path, env, 0.0)


def line_of(adapter):
    return f"Adapter '{adapter}' accepted 1 and rejected 0 of 1 id(s)\n"


def test_the_log_of_a_single_replica_service_is_read(tmp_path, monkeypatch):
    text = service_text_from(tmp_path, monkeypatch, {
        "ores.marketdata.service.0.log": line_of("demo-a"),
    })

    assert [x.adapter for x in parse_demand(text)] == ["demo-a"]


def test_every_replica_log_is_read(tmp_path, monkeypatch):
    text = service_text_from(tmp_path, monkeypatch, {
        "ores.marketdata.service.1.log": line_of("demo-a"),
        "ores.marketdata.service.2.log": line_of("demo-b"),
    })

    assert sorted(x.adapter for x in parse_demand(text)) == ["demo-a", "demo-b"]


def test_the_log_of_another_service_is_not_read(tmp_path, monkeypatch):
    text = service_text_from(tmp_path, monkeypatch, {
        "ores.marketdata.official.0.log": line_of("demo-a"),
    })

    assert parse_demand(text) == []


def test_the_log_of_the_derived_sources_is_read(tmp_path, monkeypatch):
    """A derived source states its silence in the synthetic service.

    The ingest states it in the marketdata service and a derived source runs in
    the synthetic one. Reading only the marketdata log is why a derived feed that
    had explained itself still looked unexplained, and why the gate stayed red
    for a reason it had already been told.
    """
    text = service_text_from(tmp_path, monkeypatch, {
        "ores.synthetic.service.0.log":
            "2026-12-05 14:21:12 [info] The derived interest rate source "
            "'derived-ir-vol': kept nothing in 0.0s, over 0 day(s) already held, "
            "leaving out 1: USD: the store holds no term fixing of USD; "
            "read 0 series, 0 point(s) in 0.0s\n",
    })

    assert compass_smoke.source_reasons(text) == {
        "derived-ir-vol": ["USD: the store holds no term fixing of USD"]}


def waiting_note():
    return "USD: the store holds no term fixing of USD"


def test_a_feed_waiting_on_an_absent_input_passes_the_gate_and_says_so():
    """The derived feed that waits for a fixing is attributed, not fatal.

    Every environment's gate was red for one absent external series. The source
    said why, the check read the sentence, and then failed on it anyway. The gate
    now passes, and the report states what the feed is waiting for.
    """
    rep = healthy()
    rep.feeds = [ticking(), latent(routes=0),
                 feed(name="derived-ir-vol", provider="orestudio",
                      session="derived-local", items=180, routes=8, ticks=0,
                      note=waiting_note(), failures=[waiting_note()])]

    assert evaluate(rep) == []
    assert [row.name for row in rep.blocked_on_an_input()] == ["derived-ir-vol"]
    assert rep.must_tick() == []

    text = render(rep)
    assert "WAITING ON AN INPUT" in text
    assert "the store holds no term fixing of USD" in text


def test_a_feed_silent_for_a_reason_that_is_not_an_input_still_fails():
    """An explanation the check does not recognise is not an excuse."""
    rep = healthy()
    rep.feeds = [ticking(), latent(routes=0),
                 feed(name="derived-ir-vol", provider="orestudio",
                      session="derived-local", items=180, routes=8, ticks=0,
                      note="the calibration diverged", failures=["the calibration diverged"])]

    reasons = evaluate(rep)

    assert any("derived-ir-vol" in reason and "holds no point" in reason
               for reason in reasons)
    assert rep.blocked_on_an_input() == []
    assert "WAITING ON AN INPUT" not in render(rep)


def test_one_absent_input_beside_one_fault_still_fails():
    """The excuse covers every reason a source states, or none of them.

    A feed silent because its input is missing and silent again because a read
    failed is a broken feed. Reading only the first reason would hide the fault
    behind the excuse.
    """
    absent, fault = waiting_note(), "GBP: the fixings of GBP cannot be read: timed out"
    rep = healthy()
    rep.feeds = [ticking(), latent(routes=0),
                 feed(name="derived-ir-vol", provider="orestudio",
                      session="derived-local", items=180, routes=8, ticks=0,
                      note=f"{absent}; {fault}", failures=[absent, fault])]

    reasons = evaluate(rep)

    assert any("derived-ir-vol" in reason and "holds no point" in reason
               for reason in reasons)
    assert rep.blocked_on_an_input() == []


def test_a_feed_that_states_no_reason_is_not_waiting_on_an_input():
    rep = healthy()
    rep.feeds = [ticking(), latent(routes=0),
                 feed(name="derived-ir-vol", provider="orestudio",
                      session="derived-local", items=180, routes=8, ticks=0)]

    assert any("derived-ir-vol" in reason for reason in evaluate(rep))
    assert rep.blocked_on_an_input() == []
