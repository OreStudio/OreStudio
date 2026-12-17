#!/usr/bin/env python3
"""Route every calendar a trade projection reads or writes through the calendar map.

    translate_trade_calendar_sites.py FILE...

A read of a *Calendar element becomes platform_calendar(RECEIVER.calendars(), READ, "Elem"); a
write becomes ore_calendar(RECEIVER.calendars(), VALUE, "Elem"). A string literal value is ORE's
own spelling of a default and is left alone. A site already translated is left alone, so a second
run changes nothing. Shapes the tool does not know are printed for a hand edit.
"""
import re
import sys
from pathlib import Path

ELEM = r'"(\w*Calendar)"'
READ = re.compile(
    r"(?P<lhs>=\s*)(?P<call>(?:\w+::)*(?:text_of|bond_instrument_projection_text_of|text_if|"
    r"optional_text|read_text|declared_scalar)\((?P<recv>\*?\w+),\s*" + ELEM + r"\))(?P<end>;)")
READ_METHOD = re.compile(
    r"(?P<lhs>=\s*)(?P<call>(?P<recv>\w+)(?P<op>\.|->)text\(" + ELEM + r"\))(?P<end>;)")
WRITE = re.compile(
    r"(?P<recv>\w+)(?P<op>\.|->)(?P<fn>set_text|set_optional_text)\(\s*" + ELEM +
    r",\s*(?P<value>[^;]*?)\);")
WRITE_FREE = re.compile(
    r"(?P<fn>write_optional_text|set_declared_scalar|text)\((?P<recv>\w+),\s*" + ELEM +
    r",\s*(?P<value>[^;]*?)\);")


def receiver(recv, op="."):
    if recv.startswith("*"):
        return recv[1:] + "->"
    return recv + op


def rewrite(text):
    text = READ.sub(lambda m: f'{m["lhs"]}platform_calendar({receiver(m["recv"])}calendars(), '
                              f'{m["call"]}, "{m[4]}"){m["end"]}', text)
    text = READ_METHOD.sub(lambda m: f'{m["lhs"]}platform_calendar({m["recv"]}{m["op"]}calendars(), '
                                     f'{m["call"]}, "{m[5]}"){m["end"]}', text)

    def write(m, elem_group):
        value = m["value"].strip()
        if value.startswith('"') or value.startswith("ore_calendar("):
            return m[0]
        elem = m[elem_group]
        recv = m["recv"] + (m["op"] if "op" in m.groupdict() and m["op"] else ".")
        head = m[0][: m[0].index("(") + 1]
        rest = m[0][m[0].index("(") + 1:]
        before_value = rest[: rest.rindex(m["value"])]
        return f'{head}{before_value}ore_calendar({recv}calendars(), {value}, "{elem}"));'

    text = WRITE.sub(lambda m: write(m, 4), text)
    text = WRITE_FREE.sub(lambda m: write(m, 3), text)
    return text


def main():
    for name in sys.argv[1:]:
        path = Path(name)
        before = path.read_text()
        after = rewrite(before)
        if after != before:
            path.write_text(after)
            print(f"rewrote {name}")
        for number, line in enumerate(after.splitlines(), 1):
            if re.search(ELEM, line) and not re.search(r"platform_calendar|ore_calendar|"
                                                       r"scalar_terms::calendar|has\(|has_if\(|"
                                                       r'set_text\(\s*"\w*Calendar",\s*"', line):
                print(f"  hand: {name}:{number}: {line.strip()}")


if __name__ == "__main__":
    main()
