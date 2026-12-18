"""The release notes read every story row of a sprint, whatever its title.

Run::

    python3 -m pytest build/scripts/tests/test_generate_release_notes.py
"""
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(REPO_ROOT / "build/scripts"))

import generate_release_notes as notes  # noqa: E402

SPRINT = """\
#+title: Sprint 99

* Mission

Ship things.

* Stories

| Story | State | Start | End | Description |
|-------+-------+-------+-----+-------------|
| [[id:A][Story: Close a story named with its prefix]] | DONE | 2026-12-01 | 2026-12-02 | Prefixed. |
| [[id:B][Storyboard the screens]] | DONE | 2026-12-01 | 2026-12-03 | Starts with the word. |
| [[id:C][Close a plain story]] | BACKLOG | | | Plain. |
"""


def test_every_story_row_is_read_and_the_header_is_not(tmp_path):
    (tmp_path / "sprint.org").write_text(SPRINT, encoding="utf-8")

    titles = [s["title"] for s in notes.parse_sprint(tmp_path)["stories"]]

    assert titles == [
        "Close a story named with its prefix",
        "Storyboard the screens",
        "Close a plain story",
    ]
