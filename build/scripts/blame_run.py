#!/usr/bin/env python3
"""File a blame report, one per environment, under a stamped run directory.

A blame is a message to the environment that owns a break, not a record trunk
keeps. Runs are stamped to the second, so two of them on the same day never
collide, and each report is filed under the environment it is addressed to:

    build/output/blame/<run>/<environment>/<title>.md

The run is ISO 8601 with a 'T' and no spaces, because it is a directory name.
`add` files into the newest run, which is why the runs sort by name.

Usage::

    python3 build/scripts/blame_run.py new
    python3 build/scripts/blame_run.py add solid_dirac "a publish notice opens the act"
    python3 build/scripts/blame_run.py path solid_dirac "a publish notice opens the act"

Prints the path it created or read, so the caller can hand it over as is.
"""

from __future__ import annotations

import argparse
import datetime
import re
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RUNS = REPO_ROOT / "build" / "output" / "blame"

TITLE_PREFIX = "# Blame: "

SKELETON = """# Blame: {title}

| Field | Value |
|-------+-------|
| Environment | `{environment}` |
| Commit | |
| Pull request | |
| First red | |
| State | hand over |

**The issue in one line.**

## What happened

## Evidence

```
```

## Proposed fixes

- 
"""


def slug(title: str) -> str:
    """The title as a file name: lower case, hyphens, no punctuation."""
    text = re.sub(r"[^a-z0-9]+", "-", title.lower()).strip("-")
    return f"{text}.md"


def newest_run() -> Path:
    runs = sorted(p for p in RUNS.iterdir() if p.is_dir()) if RUNS.is_dir() else []
    if not runs:
        sys.exit("no blame run yet: run 'blame_run.py new' first")
    return runs[-1]


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    sub.add_parser("new", help="stamp a new run and print its directory")
    add = sub.add_parser("add", help="file one report in the newest run")
    add.add_argument("environment", help="the environment the report is addressed to")
    add.add_argument("title", help="the issue, in one line")
    path = sub.add_parser("path", help="print the path a report would have")
    path.add_argument("environment")
    path.add_argument("title")
    args = parser.parse_args()

    if args.command == "new":
        stamp = datetime.datetime.now(datetime.UTC).strftime("%Y-%m-%dT%H:%M:%SZ")
        run = RUNS / stamp
        run.mkdir(parents=True, exist_ok=True)
        print(run)
        return 0

    run = newest_run()
    target = run / args.environment / slug(args.title)
    if args.command == "path":
        print(target)
        return 0

    target.parent.mkdir(parents=True, exist_ok=True)
    if not target.exists():
        target.write_text(
            SKELETON.format(title=args.title, environment=args.environment),
            encoding="utf-8")
    print(target)
    return 0


if __name__ == "__main__":
    sys.exit(main())
