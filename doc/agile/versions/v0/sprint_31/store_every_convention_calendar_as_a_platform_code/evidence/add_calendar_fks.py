"""Add a calendar soft foreign key to each calendar column named on the command line.

Usage: add_calendar_fks.py FUNCTION model.org:column[:nullable] ...
"""
import re
import sys

function = sys.argv[1]
for spec in sys.argv[2:]:
    path, column, *rest = spec.split(":")
    s = open(path).read()
    if re.search(rf"^\*\* {column}\n:PROPERTIES:\n(?:.*\n)*?:exists_function:", s, re.M) and \
            f"\n** {column}\n:PROPERTIES:\n:table:           ores_refdata_calendars_tbl" in s:
        continue
    col = re.search(rf"^\*\* {column}\n:PROPERTIES:\n((?:.*\n)*?):END:", s, re.M)
    nullable = re.search(r":nullable:\s*(\w+)", col.group(1)).group(1) if col else "true"
    what = "platform calendar code" if function.endswith("code_exists_fn") else \
        "platform calendar code, or codes joined by commas"
    entry = (f"** {column}\n:PROPERTIES:\n:table:           ores_refdata_calendars_tbl\n"
             f":target_column:   code\n:nullable:        {nullable}\n"
             f":exists_function: {function}\n"
             f":error_message:   Invalid {column}: %. It is not a {what}.\n:END:\n")
    if "\n* Foreign keys\n" in s:
        i = s.index("\n* Foreign keys\n") + len("\n* Foreign keys\n")
        s = s[:i] + "\n" + entry + s[i:]
    else:
        m = re.search(r"\n\* (SQL|Insert trigger|C\+\+|Presentation)\n", s)
        s = s[:m.start()] + "\n\n* Foreign keys\n\n" + entry + s[m.start():]
    open(path, "w").write(s)
    print(f"{path}: {column} ({nullable})")
