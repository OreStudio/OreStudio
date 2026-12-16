"""Route each calendar element of an ORE projection through the translation.

A read of a calendar element, such as text_of(v, "FixingCalendar"), becomes
platform_calendar(text_of(v, "FixingCalendar"), "FixingCalendar"); a write,
such as w.set_text("FixingCalendar", x), becomes
w.set_text("FixingCalendar", ore_calendar(x, "FixingCalendar")). The script is
idempotent: a site already routed is left as it is.

Usage: translate_calendar_sites.py FILE:Element[,Element...] ...
"""
import re
import sys

READS = ("text_of", "opt_text", "required_text", "optional_text", "text_if", "declared_text")
WRITES = ("set_text", "set_optional_text", "write_optional_text")


def call_end(s, open_paren):
    depth = 0
    for i in range(open_paren, len(s)):
        if s[i] == "(":
            depth += 1
        elif s[i] == ")":
            depth -= 1
            if depth == 0:
                return i
    raise ValueError("unbalanced call")


def rewrite(s, element):
    out = []
    i = 0
    pattern = re.compile(r"\b(%s|%s)\(" % ("|".join(READS), "|".join(WRITES)))
    while True:
        m = pattern.search(s, i)
        if not m:
            out.append(s[i:])
            return "".join(out)
        start, paren = m.start(), m.end() - 1
        end = call_end(s, paren)
        args = s[paren + 1:end]
        literal = f'"{element}"'
        before = s[max(0, start - 40):start]
        routed = "platform_calendar(" in before[-20:] or "ore_calendar(" in args
        if m.group(1) in READS and re.search(rf",\s*{re.escape(literal)}\s*$", args) and not routed:
            out.append(s[i:start])
            out.append(f"platform_calendar({s[start:end + 1]}, {literal})")
        elif m.group(1) in WRITES and re.match(rf"\s*{re.escape(literal)}\s*,", args) and not routed:
            comma = args.index(",")
            value = args[comma + 1:].strip()
            out.append(s[i:paren + 1])
            out.append(f"{literal}, ore_calendar({value}, {literal}))")
        else:
            out.append(s[i:end + 1])
        i = end + 1


for spec in sys.argv[1:]:
    path, elements = spec.split(":")
    s = open(path).read()
    for element in elements.split(","):
        s = rewrite(s, element)
    if '#include "ores.ore.core/domain/calendar_fields.hpp"' not in s:
        s = re.sub(r'(#include "[^"]+"\n)', r'\1#include "ores.ore.core/domain/calendar_fields.hpp"\n', s, count=1)
    open(path, "w").write(s)
