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
    status, raw = call_of(base, request["person"])(
        request["address"], request["body"], request["method"], 60.0)
    try:
        return status, shapes.shape_of(json.loads(raw))
    except (json.JSONDecodeError, UnicodeDecodeError):
        return status, {"bytes": bool(raw)}


tally = collections.Counter()
compared, different, unpaired = set(), collections.defaultdict(set), set()
for request in requests:
    path = request["address"].split("?")[0]
    route = route_of(request["method"], path)
    if route is None:
        unpaired.add(f"{request['method']} {path}")
        tally["unpaired"] += 1
        continue
    if request["method"] != "GET" and not READS.match(path):
        tally["writes, not sent"] += 1
        continue
    old_status, old = answer_of(sys.argv[3], request)
    new_status, new = answer_of(sys.argv[4], request)
    compared.add(route)
    tally["compared"] += 1
    if old_status != new_status:
        different[route].add(f"status: BFF {old_status}, gateway {new_status}; {request['address']}")
    for found in shapes.differences(old, new):
        different[route].add(f"{found['path']}: BFF {json.dumps(found['expected'])[:160]}, "
                             f"gateway {json.dumps(found['actual'])[:160]}")

print(dict(tally))
print(f"{len(compared)} paired routes compared, {len(different)} with a difference")
for route in sorted(different):
    print(route)
    for line in sorted(different[route]):
        print(f"  {line}")
print("Requests with no pair:")
for line in sorted(unpaired):
    print(f"  {line}")
print("Paired routes compared:")
for route in sorted(compared):
    print(f"  {route}")
