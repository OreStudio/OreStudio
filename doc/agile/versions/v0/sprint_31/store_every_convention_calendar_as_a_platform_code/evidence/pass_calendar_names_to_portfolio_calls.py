#!/usr/bin/env python3
"""Add a calendar name map argument to every call of the portfolio entry points in a file.

    pass_calendar_names_to_portfolio_calls.py EXPRESSION FILE...

Each entry point takes the map at a fixed position, before its optional arguments. A call with
as many arguments as the function had before gains EXPRESSION at that position; a call with
more already passes it and is left alone, so a second run changes nothing. Calls nested in a
call are reached by repeating the pass until it changes nothing.
"""
import re
import sys
from pathlib import Path

# name: (position of the map, fewest arguments before, most arguments before)
SPEC = {
    "portfolio_projection::map": (1, 1, 2),
    "portfolio_projection::reverse": (2, 2, 3),
    "import_portfolio_with_context": (1, 1, 1),
    "export_portfolio": (2, 2, 3),
    "export_portfolio_leaving_out": (2, 2, 3),
    "roundtrip_portfolio": (1, 1, 2),
    "ore_import_planner": (3, 3, 3),
}
NAME = re.compile(r"\b(portfolio_projection::map|portfolio_projection::reverse|"
                  r"import_portfolio_with_context|export_portfolio_leaving_out|export_portfolio|"
                  r"roundtrip_portfolio|ore_import_planner(?:\s+\w+)?)\s*\(")


def split_arguments(text, open_paren):
    """The top-level argument spans of the call whose ( is at open_paren, and its ) index."""
    depth, start, spans = 0, open_paren + 1, []
    for i in range(open_paren, len(text)):
        ch = text[i]
        if ch in "([{":
            depth += 1
        elif ch in ")]}":
            depth -= 1
            if depth == 0:
                if text[start:i].strip():
                    spans.append((start, i))
                return spans, i
        elif ch == "," and depth == 1:
            spans.append((start, i))
            start = i + 1
    raise ValueError("unbalanced call")


def rewrite(text, expression):
    out, pos = [], 0
    for m in NAME.finditer(text):
        if m.start() < pos:
            continue
        key = m.group(1).split()[0]
        position, fewest, most = SPEC[key]
        spans, close = split_arguments(text, m.end() - 1)
        if not fewest <= len(spans) <= most:
            continue
        if any(text[a:b].strip() == expression for a, b in spans):
            continue
        if position < len(spans):
            at = spans[position][0]
            out.append(text[pos:at])
            lead = len(text[at:]) - len(text[at:].lstrip())
            out.append(text[at:at + lead] + expression + ", ")
            pos = at + lead
        else:
            out.append(text[pos:close])
            out.append(", " + expression)
            pos = close
    out.append(text[pos:])
    return "".join(out)


def main():
    expression, files = sys.argv[1], sys.argv[2:]
    for name in files:
        path = Path(name)
        before = path.read_text()
        after, previous = rewrite(before, expression), before
        while after != previous:
            after, previous = rewrite(after, expression), after
        if after != before:
            path.write_text(after)
            print(f"rewrote {name}")


if __name__ == "__main__":
    main()
