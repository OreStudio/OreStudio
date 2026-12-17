#!/usr/bin/env python3
"""Pass each record's calendar names to the calendar translators in a file.

    pass_record_calendars_to_translators.py FILE...

platform_calendar and ore_calendar take the calendar name map as their first argument. A call
inside a writer's set_text or set_optional_text passes that writer's calendars(); a call around
optional_text_field passes the calendars() of the reader it reads. A call whose receiver this
cannot find is printed, for a hand edit. A call that already passes calendars() is left alone.
"""
import re
import sys
from pathlib import Path

CALL = re.compile(r"\b(platform_calendar|ore_calendar)\(")
SETTER = re.compile(r"\b(\w+)\s*(?:\.|->)\s*set_(?:optional_)?text\(")
READ = re.compile(r"optional_text_field\((\w+),")


def receiver(text, start, end):
    """The record whose calendars a call between start and end translates through."""
    statement = text[max(text.rfind(";", 0, start), text.rfind("{", 0, start)) + 1:start]
    setters = SETTER.findall(statement)
    if setters:
        return setters[-1]
    found = READ.match(text, end)
    return found.group(1) if found else None


def rewrite(path):
    text = path.read_text()
    out, pos, missed = [], 0, []
    for m in CALL.finditer(text):
        if text.startswith("calendars()", m.end()) or ".calendars()" in text[m.end():m.end() + 40]:
            continue
        name = receiver(text, m.start(), m.end())
        if name is None:
            missed.append(text.count("\n", 0, m.start()) + 1)
            continue
        out.append(text[pos:m.end()])
        out.append(f"{name}.calendars(), ")
        pos = m.end()
    out.append(text[pos:])
    path.write_text("".join(out))
    for line in missed:
        print(f"{path}:{line}: no receiver found")


if __name__ == "__main__":
    for name in sys.argv[1:]:
        rewrite(Path(name))
