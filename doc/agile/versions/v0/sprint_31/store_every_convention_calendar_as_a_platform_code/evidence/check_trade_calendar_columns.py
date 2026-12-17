#!/usr/bin/env python3
"""Give every calendar column of the trading entity models the calendar expression check.

    check_trade_calendar_columns.py MODEL...

A trade column may hold a joint calendar, its member codes joined by commas, so each column
named *calendar gains a foreign key entry whose insert trigger calls
ores_refdata_calendar_expression_valid_fn. A model that has the entry already is left alone, so
a second run changes nothing. Field groups are skipped: they make C++ structs, not tables.
"""
import re
import sys
from pathlib import Path

FIELD = re.compile(r"^\*\* ([a-z_]*calendar)\n:PROPERTIES:\n(.*?):END:", re.M | re.S)


def entry(field, nullable):
    return (f"** {field}\n"
            ":PROPERTIES:\n"
            ":table:           ores_refdata_calendars_tbl\n"
            ":target_column:   code\n"
            f":nullable:        {'true' if nullable else 'false'}\n"
            ":exists_function: ores_refdata_calendar_expression_valid_fn\n"
            f":error_message:   Invalid {field}: %. It is not a platform calendar code, "
            "or codes joined by commas.\n"
            ":END:\n\n")


def rewrite(text):
    if "#+type: ores.codegen.field_group" in text:
        return text
    head = text.split("\n* Foreign keys", 1)[0]
    fields = [(m[1], ":nullable:    true" in m[2] or re.search(r":nullable:\s+true", m[2]))
              for m in FIELD.finditer(head)]
    if not fields:
        return text
    keys = text.split("\n* Foreign keys", 1)[1] if "\n* Foreign keys" in text else ""
    keys = re.split(r"\n\* (?!Foreign keys)", keys, maxsplit=1)[0]
    added = "".join(entry(f, bool(n)) for f, n in fields if f"\n** {f}\n" not in "\n" + keys)
    if not added:
        return text
    if "\n* Foreign keys\n" in text:
        before, after = text.split("\n* Foreign keys\n", 1)
        return before + "\n* Foreign keys\n\n" + added + after.lstrip("\n")
    before, after = text.split("\n* SQL\n", 1)
    return before.rstrip("\n") + "\n\n* Foreign keys\n\n" + added + "* SQL\n" + after


def main():
    for name in sys.argv[1:]:
        path = Path(name)
        before = path.read_text()
        after = rewrite(before)
        if after != before:
            path.write_text(after)
            print(f"rewrote {name}")


if __name__ == "__main__":
    main()
