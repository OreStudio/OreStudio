"""Move a test's joint convention calendars into member rows.

A test that sets ibor_index_convention::fixing_calendar or
swap_convention::fixed_calendar states a calendar the conventions now hold as
member rows. Each such assignment is removed, and the convention_set that
holds the convention gains its members. Calendar literals on calendar lines
are rewritten from ORE's names to platform codes.

Usage: move_test_calendars_to_members.py FILE...
"""
import re
import sys

CODES = {"US": "UnitedStates.Settlement", "UK": "UnitedKingdom.Settlement",
         "US-GOV": "UnitedStates.GovernmentBond", "CH": "Switzerland",
         "US,UK": "UnitedKingdom.Settlement,UnitedStates.Settlement"}
HELPERS = '''
ores::refdata::domain::ibor_index_convention_fixing_calendar
fixing_member(const ores::refdata::domain::ibor_index_convention& c, std::string code) {
    ores::refdata::domain::ibor_index_convention_fixing_calendar m;
    m.id = c.id + "|" + code;
    m.convention_id = c.id;
    m.calendar_code = std::move(code);
    return m;
}

ores::refdata::domain::swap_convention_fixed_calendar
fixed_member(const ores::refdata::domain::swap_convention& c, std::string code) {
    ores::refdata::domain::swap_convention_fixed_calendar m;
    m.id = c.id + "|" + code;
    m.convention_id = c.id;
    m.calendar_code = std::move(code);
    return m;
}
'''


def closing(s, open_brace):
    depth = 0
    for i in range(open_brace, len(s)):
        if s[i] == "{":
            depth += 1
        elif s[i] == "}":
            depth -= 1
            if depth == 0:
                return i
    raise ValueError("unbalanced braces")


def code_of(name):
    return CODES.get(name, name)


def kind_of(s, var, before):
    """The convention type @p var is declared as, following one auto copy."""
    for _ in range(2):
        found = re.findall(rf"(?:domain::(\w+)\s+{var};|auto {var} = (\w+);)", s[:before])
        if not found:
            return ""
        kind, source = found[-1]
        if kind:
            return kind
        var = source
    return ""


def rewrite(s):
    assignment = re.compile(r'\n[ \t]*(\w+)\.(fixing_calendar|fixed_calendar) = "([^"]*)";')
    pending = []
    out = []
    last = 0
    for m in assignment.finditer(s):
        var, field, name = m.groups()
        kind = kind_of(s, var, m.start())
        out.append(s[last:m.start()])
        last = m.end()
        if kind not in ("ibor_index_convention", "swap_convention"):
            out.append(m.group(0).replace(f'"{name}"', f'"{code_of(name)}"'))
            continue
        member = "fixing_member" if kind == "ibor_index_convention" else "fixed_member"
        family = "ibor_fixing_calendars" if member == "fixing_member" else "swap_fixed_calendars"
        pending.append((sum(map(len, out)), var, family,
                        [f'{member}({var}, "{c}")' for c in code_of(name).split(",")]))
    out.append(s[last:])
    s = "".join(out)
    # Attach the members to the convention_set that names each convention.
    for at, var, family, members in reversed(pending):
        for opener in re.finditer(r"(convention_set\s*\{|return \{)", s[at:]):
            begin = at + opener.end() - 1
            end = closing(s, begin)
            body = s[begin:end]
            if re.search(rf"\b{var}\b", body) and (".ibor_indices" in body or ".swaps" in body):
                existing = re.search(rf"\.{family} = \{{", body)
                if existing:
                    inner_open = begin + existing.end() - 1
                    inner_close = closing(s, inner_open)
                    s = s[:inner_close] + ", " + ", ".join(members) + s[inner_close:]
                else:
                    insert = f", .{family} = {{{', '.join(members)}}}"
                    if family == "ibor_fixing_calendars" and ".swap_fixed_calendars" in body:
                        j = begin + body.index(", .swap_fixed_calendars")
                        s = s[:j] + insert + s[j:]
                    else:
                        s = s[:end] + insert + s[end:]
                break
        else:
            raise SystemExit(f"no convention_set names {var}")
    # Calendar literals the builders now hand on as codes.
    s = re.sub(r'((?:calendar|fix_calendar)\b[^\n]*?)"(US|UK|US-GOV|CH)"',
               lambda m: m.group(1) + f'"{code_of(m.group(2))}"', s)
    if "fixing_member(" in s or "fixed_member(" in s:
        if "fixing_member(const" not in s:
            s = re.sub(r"(\nnamespace \{\n)", r"\1" + HELPERS.replace("\\", "\\\\"), s, count=1)
        for header in ("ibor_index_convention_fixing_calendar", "swap_convention_fixed_calendar"):
            include = f'#include "ores.refdata.api/domain/{header}.hpp"\n'
            if include not in s:
                s = re.sub(r'(#include "[^"]+"\n)', r"\1" + include, s, count=1)
    return s


for path in sys.argv[1:]:
    text = open(path).read()
    open(path, "w").write(rewrite(text))
