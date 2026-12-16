#!/usr/bin/env python3
"""Add a calendar name map argument to every call of the conventions entry points in a file.

    pass_calendar_names_to_convention_calls.py EXPRESSION FILE...

split_conventions, join_conventions, conventions_difference, import_conventions,
export_conventions and xml::roundtrip take the map the caller loaded as their last argument.
Each call in FILE gains EXPRESSION as that argument. A name passed as a function pointer, with
no call after it, becomes a lambda that passes EXPRESSION. A call that already passes it is
left alone, so a second run changes nothing.
"""
import re
import sys
from pathlib import Path

ARITY = {"split_conventions": 1, "join_conventions": 1, "conventions_difference": 3,
         "import_conventions": 1, "export_conventions": 1, "roundtrip": 2}
LAMBDA = {
    "split_conventions": "[](const auto& v) {{ return {q}split_conventions(v, {e}); }}",
    "join_conventions": "[](const auto& p) {{ return {q}join_conventions(p, {e}); }}",
    "conventions_difference": ("[](const auto& a, const auto& b, const std::string& path) {{ "
                               "return {q}conventions_difference(a, b, path, {e}); }}"),
}
NAME = re.compile(r"(&?)((?:[A-Za-z_]\w*::)*)\b(" + "|".join(ARITY) + r")\b")


def arguments(text, open_paren):
    """The top-level argument count of the call whose ( is at open_paren, and its ) index."""
    depth, count, empty = 0, 1, True
    for i in range(open_paren, len(text)):
        ch = text[i]
        if ch in "([{":
            depth += 1
        elif ch in ")]}":
            depth -= 1
            if depth == 0:
                return (0 if empty else count), i
        elif ch == "," and depth == 1:
            count += 1
        elif not ch.isspace() and depth >= 1:
            empty = False
    raise ValueError("unbalanced call")


def rewrite(text, expression):
    out, pos = [], 0
    for m in NAME.finditer(text):
        if m.start() < pos:
            continue
        ampersand, qualifier, name = m.groups()
        rest = m.end()
        while rest < len(text) and text[rest].isspace():
            rest += 1
        before = text[:m.start()].rstrip()
        if before.endswith(("::", ".")) and not qualifier:
            continue
        if re.search(r"(conventions_package|conventions|std::string|roundtrip_summary|auto)\s*$",
                     before) and rest < len(text) and text[rest] == "(":
            continue
        if rest < len(text) and text[rest] == "(":
            count, close = arguments(text, rest)
            if count == ARITY[name]:
                out.append(text[pos:close])
                out.append(", " + expression)
                pos = close
        elif name in LAMBDA and (ampersand or text[rest] in ",)"):
            if name == "roundtrip":
                continue
            out.append(text[pos:m.start()])
            out.append(LAMBDA[name].format(q=qualifier, e=expression))
            pos = m.end()
    out.append(text[pos:])
    return "".join(out)


def main():
    expression, files = sys.argv[1], sys.argv[2:]
    for name in files:
        path = Path(name)
        before = path.read_text()
        # A pass edits the outermost call of a nest and skips the calls inside it,
        # so the passes repeat until one changes nothing.
        after, previous = rewrite(before, expression), before
        while after != previous:
            after, previous = rewrite(after, expression), after
        if after != before:
            path.write_text(after)
            print(f"rewrote {name}")


if __name__ == "__main__":
    main()
