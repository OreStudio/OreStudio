"""Copies the book's hand-written proposal files to the portfolio's names.

The copy is the starting point of the portfolio's proposal: the names are
renamed, and the lines that list the book's own columns are left for a person
to rewrite. Run from the repository root. It refuses to overwrite a file.
"""
import pathlib
import re
import sys

SOURCES = [
    "projects/ores.refdata/api/include/ores.refdata.api/workflow/book_apply_workflow.hpp",
    "projects/ores.refdata/api/src/workflow/book_apply_workflow.cpp",
    "projects/ores.refdata/modeling/ores.refdata.book_proposal_operations.org",
    "projects/ores.refdata/service/include/ores.refdata.service/service/book_proposal.hpp",
    "projects/ores.refdata/service/src/service/book_proposal.cpp",
    "projects/ores.refdata/service/include/ores.refdata.service/messaging/book_apply_step_handler.hpp",
    "projects/ores.refdata/service/include/ores.refdata.service/messaging/book_proposal_handler.hpp",
    "projects/ores.refdata/service/include/ores.refdata.service/messaging/book_proposal_mapping.hpp",
    "projects/ores.refdata/service/src/messaging/book_proposal_mapping.cpp",
    "projects/ores.refdata/core/tests/book_proposal_fixtures.hpp",
    "projects/ores.refdata/core/tests/messaging_book_proposal_mapping_tests.cpp",
    "projects/ores.refdata/core/tests/service_book_proposal_tests.cpp",
    "projects/ores.refdata/core/tests/service_book_gate_tests.cpp",
    "projects/ores.refdata/core/tests/workflow_book_apply_workflow_tests.cpp",
]

# A word that holds "book" and is not the book: left as it stands.
KEEP = ["booking", "bookkeeping"]


def rename(text: str) -> str:
    held = {}
    for i, word in enumerate(KEEP):
        token = f"\x00{i}\x00"
        held[token] = word
        text = re.sub(word, token, text, flags=re.IGNORECASE)
    text = text.replace("BOOK", "PORTFOLIO").replace("Book", "Portfolio").replace("book", "portfolio")
    for token, word in held.items():
        text = text.replace(token, word)
    return text


def main() -> int:
    for source in SOURCES:
        src = pathlib.Path(source)
        dst = pathlib.Path(rename(source))
        if dst.exists():
            print(f"exists, not written: {dst}")
            continue
        dst.write_text(rename(src.read_text()))
        print(f"wrote {dst}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
