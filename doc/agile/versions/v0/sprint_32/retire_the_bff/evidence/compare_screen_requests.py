#!/usr/bin/env python3
"""Sends each recorded read to both servers and compares the shapes of the answers.

Usage: compare_screen_requests.py <repository root> <requests.json> <bff address> <gateway address>

A read is a GET, or a POST of READS below: an address whose body is only a question.
Any other request would write, so it is counted and never sent.
"""
import collections
import json
import pathlib
import re
import sys

repo = pathlib.Path(sys.argv[1]).resolve()
sys.path.insert(0, str(repo / "build/scripts"))
import check_answer_shapes as shapes  # noqa: E402

READS = re.compile(
    r"^/api/(curves/(compute|evolution|families|fx-forward-ladder|published|published-sets|series"
    r"|series-by-id|series-list|slice|snapshot)|market/[a-z-]+|marketdata/produced-objects"
    r"|marketdata/quotes/vols-by-delta|oresmd/[a-z-]+|synthetic/(convert|simulate|preview)/[a-z-]+"
    r"|tenors/(preview-resolution|resolve|resolve-convention)|trading/booking/validate-script"
    r"|[a-z-]+/preview)$")

requests = json.loads(pathlib.Path(sys.argv[2]).read_text())
pairs = {(p["method"], p["address"]) for p in shapes.pairs_of(
    shapes.inventory_rows((repo / shapes.INVENTORY).read_text()))}
patterns = [(method, address, re.compile("^" + re.escape(address).replace(r"\{\}", "[^/]+") + "$"))
            for method, address in sorted(pairs, key=lambda pair: pair[1].count("{}"))]


def route_of(method: str, path: str):
    for known, address, pattern in patterns:
        if known == method.lower() and pattern.match(path):
            return f"{method} {address}"
    return None


calls = {}


def call_of(base: str, person: str):
    if (base, person) not in calls:
        calls[(base, person)] = shapes.session_at(base, person, shapes.PASSWORD)
    return calls[(base, person)]


def answer_of(base: str, request: dict):
    call = call_of(base, request["person"])
    try:
        status, raw = call(request["address"], request["body"], request["method"], 60.0)
    except TimeoutError:
        return "no answer in 60 s", None
    try:
        return status, shapes.shape_of(json.loads(raw))
    except (json.JSONDecodeError, UnicodeDecodeError):
        return status, {"bytes": bool(raw)}


tally = collections.Counter()
compared, different = set(), collections.defaultdict(set)
gateway_only, unsent = set(), set()
# The BFF goes on reading every fixing after these two time out, which slows
# whatever is sent next, so they are sent last.
requests.sort(key=lambda one: one["address"].startswith("/api/marketdata/public-rates"))
for request in requests:
    path = request["address"].split("?")[0]
    route = route_of(request["method"], path)
    if request["method"] != "GET" and not READS.match(path):
        tally["writes or unknown posts, not sent"] += 1
        unsent.add(f"{request['method']} {path}")
        continue
    old_status, old = answer_of(sys.argv[3], request)
    if route is None:
        # A family pairs many resources at one address, so the BFF's answer decides.
        route = f"{request['method']} {path}"
        if old_status == 404:
            gateway_only.add(route)
            tally["the BFF has no such route"] += 1
            continue
    new_status, new = answer_of(sys.argv[4], request)
    compared.add(route)
    tally["compared"] += 1
    if old_status != new_status:
        different[route].add(f"status: BFF {old_status}, gateway {new_status}; {request['address']}")
    if old is None or new is None:
        continue
    for found in shapes.differences(old, new):
        different[route].add(f"{found['path']}: BFF {json.dumps(found['expected'])[:160]}, "
                             f"gateway {json.dumps(found['actual'])[:160]}")

print(dict(tally))
print(f"{len(compared)} routes compared, {len(different)} with a difference")
for route in sorted(different):
    print(route)
    for line in sorted(different[route]):
        print(f"  {line}")
print("Requests the BFF has no route for:")
for line in sorted(gateway_only):
    print(f"  {line}")
print("Requests not sent:")
for line in sorted(unsent):
    print(f"  {line}")
print("Routes compared:")
for route in sorted(compared):
    print(f"  {route}")
