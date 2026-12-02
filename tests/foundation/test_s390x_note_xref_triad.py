#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""s390x NCG ``Note`` cross-reference triad (INV-QUAL-004 mechanical gate).

The ``Note [Title]`` / ``See Note [Title]`` cross-reference linter
(``scripts/lint_ghc_quality.py``) requires exact-title matches between
every ``See Note`` reference and its ``Note`` definition. The s390x
Slice 10 TLS note is defined as ``Note [s390x Slice 10 TLS GD/LD
relaxation]`` but several ``See Note`` references spelled it with an
escaped slash (``GD\\/LD``), which dangles mechanically:

* regression: the linter reports zero ``note-dangling`` findings over
  all ``native-hs/codegen/S390x*`` files (3 before the fix).
* positive (+): an independent re-derivation (comment-paragraph join,
  no linter code) resolves every ``See``/``and``/``or Note``
  reference in the S390x files to a ``Note`` definition, including
  line-wrapped references, and pins the canonical TLS title.
* negative (-): synthetic files carrying a bogus title, and the exact
  escaped-slash mismatch class, are flagged ``note-dangling`` --
  detection fails closed, never silent.
"""

from __future__ import annotations

import json
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
LINT = ROOT / "scripts" / "lint_ghc_quality.py"

S390X_FILES = sorted(CODEGEN.glob("S390x*.hs"))

CANONICAL_TLS_NOTE = "s390x Slice 10 TLS GD/LD relaxation"


def lint_findings(paths: list[Path]) -> list[dict]:
    with tempfile.NamedTemporaryFile(
        suffix=".json", delete=False
    ) as tmp:
        out = tmp.name
    proc = subprocess.run(
        ["python3", str(LINT), "--json", out, *(str(p) for p in paths)],
        capture_output=True,
        text=True,
        timeout=120,
    )
    _ = proc
    with open(out, encoding="utf-8") as fh:
        data = json.load(fh)
    if isinstance(data, dict):
        return data.get("findings", data)
    return data


def logical_comment_paragraphs(path: Path) -> list[str]:
    """Join consecutive ``--`` comment lines into paragraphs."""
    paras: list[str] = []
    buf: list[str] = []
    for raw in path.read_text(encoding="utf-8").splitlines():
        stripped = raw.strip()
        if stripped.startswith("--"):
            buf.append(stripped[2:].strip())
        else:
            if buf:
                paras.append(" ".join(buf))
                buf = []
    if buf:
        paras.append(" ".join(buf))
    return paras


def note_titles(path: Path) -> tuple[set[str], set[str]]:
    """Return (definitions, references) of Note titles in one file."""
    defs: set[str] = set()
    refs: set[str] = set()
    for para in logical_comment_paragraphs(path):
        for match in re.finditer(r"(?:^|[\s(])Note \[([^\]]+)\]", para):
            start = match.start()
            context = para[max(0, start - 12):start]
            title = re.sub(r"\s+", " ", match.group(1)).strip()
            if re.search(r"(See|and|or)\s*$", context):
                refs.add(title)
            else:
                defs.add(title)
    return defs, refs


class S390xNoteXrefTriad(unittest.TestCase):
    def test_regression_no_dangling_notes(self) -> None:
        findings = lint_findings(S390X_FILES)
        dangling = [f for f in findings if f.get("rule") == "note-dangling"]
        self.assertEqual(
            dangling,
            [],
            msg="dangling Note references: %s" % dangling,
        )

    def test_positive_all_see_notes_resolve(self) -> None:
        all_defs: set[str] = set()
        all_refs: dict[str, list[str]] = {}
        for path in S390X_FILES:
            defs, refs = note_titles(path)
            all_defs |= defs
            for title in refs:
                all_refs.setdefault(title, []).append(path.name)
        self.assertIn(CANONICAL_TLS_NOTE, all_defs)
        self.assertGreaterEqual(
            len(all_refs.get(CANONICAL_TLS_NOTE, [])), 1
        )
        unresolved = {
            title: sorted(files)
            for title, files in all_refs.items()
            if title not in all_defs
        }
        self.assertEqual(unresolved, {})

    def test_negative_bogus_note_detected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bogus = Path(tmp) / "Bogus.hs"
            bogus.write_text(
                "module Bogus where\n"
                "-- See Note [s390x no such note 999].\n",
                encoding="utf-8",
            )
            findings = lint_findings([bogus])
            rules = [f.get("rule") for f in findings]
            self.assertIn("note-dangling", rules)

    def test_negative_escaped_slash_mismatch_detected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            mismatch = Path(tmp) / "Mismatch.hs"
            mismatch.write_text(
                "module Mismatch where\n"
                "-- Note [s390x Slice 10 TLS GD/LD relaxation]\n"
                "-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~\n"
                "-- A definition with a plain slash.\n"
                "-- See Note [s390x Slice 10 TLS GD\\/LD relaxation].\n",
                encoding="utf-8",
            )
            findings = lint_findings([mismatch])
            dangling = [
                f for f in findings if f.get("rule") == "note-dangling"
            ]
            self.assertEqual(len(dangling), 1)


if __name__ == "__main__":
    unittest.main()
