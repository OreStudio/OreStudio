#!/usr/bin/env python3
"""No C++ outside the platform time module formats a date, a time or an instant.

ores::platform::time::datetime owns the shapes: to_iso8601_utc writes an
instant, to_iso8601_date a date and to_iso8601_time a time of day. A
translation unit that writes one of them with its own format string is a second
spelling, and a second spelling is where a precision or a separator drifts. The
instant sweep found three such formatters stating three different precisions.

This check searches every tracked C++ source outside the time module and the
test suites for the chrono format strings that write those shapes, and for the
hand-padded year-month-day. It also searches the SQL, in both the scripts and
the statements C++ holds, for a to_char that renders an instant with a space
instead of the T. ORE's basic form, YYYYMMDD, is a different shape
that ORE's own quote keys require, so it is not searched.

The check reads std::format specifications and the hand-padded form only. A
strftime or put_time format string is not searched: outside the time module
the only ones are a log line's layout and a reader's format, and neither states
a wire value. A to_char that states the T is not checked for its six fraction
digits. Test suites are excluded, so a test may state a shape of its own.
"""
import re
import subprocess
import sys
from pathlib import Path

PATTERN = r"\{:%(FT|F\}|Y-%m-%d|H:%M:%S|T\})|\{:04d?\}-\{:02d?\}-\{:02d?\}|YYYY-MM-DD HH24"

PATHSPECS = (
    "projects/*.cpp",
    "projects/*.hpp",
    "projects/*.sql",
    ":!projects/ores.platform/src/time/*",
    ":!projects/*/tests/*",
)


def offenders(root: Path) -> list[str]:
    run = subprocess.run(
        ["git", "grep", "-n", "-E", PATTERN, "--", *PATHSPECS],
        cwd=root, capture_output=True, text=True)
    if run.returncode not in (0, 1):
        raise RuntimeError(run.stderr)
    return [line for line in run.stdout.splitlines() if line]


def main(root: Path) -> int:
    found = offenders(root)
    for line in found:
        print(line)
    if found:
        print(f"{len(found)} private time spelling(s): call "
              "ores::platform::time::datetime instead.")
        return 1
    print("every date, time and instant goes through the platform writers")
    return 0


if __name__ == "__main__":
    sys.exit(main(Path(__file__).resolve().parents[2]))
