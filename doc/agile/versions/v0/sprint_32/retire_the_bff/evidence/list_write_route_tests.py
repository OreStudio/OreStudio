#!/usr/bin/env python3
"""Lists each paired write route with the gateway tests that name its address.

Usage: list_write_route_tests.py <repository root>

A test that builds its address from parts is not found, so a route listed with no
test must be looked up by hand.
"""
import pathlib
import re
import sys

repo = pathlib.Path(sys.argv[1]).resolve()
sys.path.insert(0, str(repo / "build/scripts"))
import check_answer_shapes as shapes  # noqa: E402

rows = shapes.inventory_rows((repo / shapes.INVENTORY).read_text())
paths = {(row["method"], shapes.normalised(row["path"])): row["path"]
         for row in rows if row["server"] == "ores.http"}
tests = {path.name: path.read_text()
         for path in sorted((repo / "projects/ores.http").rglob("*tests.cpp"))}
writes = sorted((pair["method"], paths[(pair["method"], pair["address"])])
                for pair in shapes.pairs_of(rows) if pair["method"] != "get")
found = 0
for method, path in writes:
    template = re.escape(path).replace(r"\{", "{").replace(r"\}", "}")
    filled = re.sub(r"\{\w+\}", r'[^"/]+', template)
    named = re.compile(f'"(?:{re.escape(path)}|{filled})["?]')
    files = [name for name, text in tests.items() if named.search(text)]
    found += bool(files)
    print(f"{method.upper()} {path}: {', '.join(files) or 'no test names this address'}")
print(f"{len(writes)} paired write routes, {found} named by a test, {len(writes) - found} not")
