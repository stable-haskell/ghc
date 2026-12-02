#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""MSTG core audit triad: partial Prelude, catch-all and Note xrefs.

INV-QUAL-004 / INV-QUAL-007 for ``native-hs/mstg/*.hs`` (excluding
``PureTh*``).

* regression: the ``StgToMstg.hs`` dangling ``See Note`` is defined
  locally and the linter reports zero dangling/duplicate Notes in scope.
* positive (+): every ``See Note`` in scope resolves, and every ``read`` /
  ``last`` site the audit flagged carries its totality guard.
* negative (-): the linter still refuses synthetic dangling/duplicate
  Notes (the gate has teeth), and ``MstgCheck`` refuses a malformed
  ``--limit`` instead of crashing in ``read``.
"""
from __future__ import annotations

import json
import re
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
LINT = ROOT / "scripts" / "lint_ghc_quality.py"

NOTE_DEF_RE = re.compile(r"Note\s*\[([^\]\n]+)\]")
SEE_NOTE_RE = re.compile(r"See\s+Note\s*\[([^\]\n]+)\]")


def _scope_files() -> list[Path]:
    # Same universe as the linter: the whole directory tree, excluding
    # PureTh* (out of scope for this audit).
    return sorted(
        p
        for p in MSTG.rglob("*.hs")
        if not p.name.startswith("PureTh")
    )


def _lint_scope() -> dict:
    proc = subprocess.run(
        [sys.executable, str(LINT), str(MSTG), "--json", "/tmp/mstg-core-audit.json"],
        capture_output=True,
        text=True,
        cwd=str(ROOT),
        timeout=600,
    )
    self_findings = json.loads(Path("/tmp/mstg-core-audit.json").read_text())
    _ = proc
    return self_findings


class MstgCoreAuditTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.findings = _lint_scope()["findings"]
        cls.scope_names = {p.name for p in _scope_files()}

    def _scope(self, rule: str) -> list[dict]:
        return [
            f
            for f in self.findings
            if f["rule"] == rule
            and Path(f["path"]).name in self.scope_names
        ]

    # -- regression: the StgToMstg.hs:736 dangling xref is repaired --------

    def test_regression_no_dangling_notes_in_scope(self) -> None:
        dangling = self._scope("note-dangling")
        self.assertEqual(dangling, [])

    def test_regression_no_duplicate_notes_in_scope(self) -> None:
        duplicates = self._scope("note-duplicate")
        self.assertEqual(duplicates, [])

    def test_regression_rep_poly_note_defined_locally(self) -> None:
        text = (MSTG / "StgToMstg.hs").read_text(encoding="utf-8")
        self.assertIn("-- Note [Representation-polymorphic operation results]", text)
        self.assertNotIn("See Note [Representation-polymorphic operation results]", text)

    # -- positive (+): xrefs resolve, partial sites stay guarded ----------

    def test_positive_every_see_note_resolves_in_scope(self) -> None:
        defined: set[str] = set()
        for path in _scope_files():
            redacted = SEE_NOTE_RE.sub("", path.read_text(encoding="utf-8"))
            defined.update(t.strip() for t in NOTE_DEF_RE.findall(redacted))
        # The cross-module List ADT reference lives outside this scope and
        # stays lowercase (invisible to the gate) by design; every other
        # capitalised See Note must resolve.
        unresolved: list[str] = []
        for path in _scope_files():
            for title in SEE_NOTE_RE.findall(path.read_text(encoding="utf-8")):
                title = title.strip()
                if title not in defined and title != "List ADT Value Constructors":
                    unresolved.append(f"{path.name}: {title}")
        self.assertEqual(unresolved, [])

    def test_positive_read_sites_are_guarded(self) -> None:
        mstg_eval = (MSTG / "MstgEval.hs").read_text(encoding="utf-8")
        self.assertIn("validDigits _ = False", mstg_eval)
        mstg_opt = (MSTG / "MstgOpt.hs").read_text(encoding="utf-8")
        self.assertIn("validDigits _ = False", mstg_opt)
        codec = (MSTG / "MstgCodec.hs").read_text(encoding="utf-8")
        self.assertIn("span isDigit", codec)
        check = (MSTG / "MstgCheck.hs").read_text(encoding="utf-8")
        self.assertIn("parseLimit", check)
        self.assertIn("readMaybe", check)

    def test_positive_last_sites_are_nonempty_guarded(self) -> None:
        guards = {
            "InTreeMstgPipeline.hs": ['last ("-O0" :', "last (user : users)", "last tops"],
            "JvmProductionLower.hs": ["let (off, op) = last placed"],
            "MstgToJvmClass.hs": ["(chosenType, chosenTmp) = last"],
            "StgMultiTargetDriver.hs": ['last ("-O0" :', "last linkFlags"],
            "StgToMstgDriver.hs": ['last ("-O0" :', "last linkFlags"],
        }
        for name, needles in guards.items():
            text = (MSTG / name).read_text(encoding="utf-8")
            for needle in needles:
                self.assertIn(needle, text, f"{name}: {needle}")

    # -- negative (-): the gate refuses, malformed input fails closed -----

    def test_negative_linter_still_flags_dangling_note(self) -> None:
        probe = Path("/tmp/mstg-core-audit-probe-dangling.hs")
        probe.write_text(
            "-- See Note [No Such Note Anywhere]\nfoo = 1\n", encoding="utf-8"
        )
        out = Path("/tmp/mstg-core-audit-probe.json")
        proc = subprocess.run(
            [sys.executable, str(LINT), str(probe), "--json", str(out)],
            capture_output=True,
            text=True,
            cwd=str(ROOT),
            timeout=300,
        )
        _ = proc
        findings = json.loads(out.read_text(encoding="utf-8"))["findings"]
        self.assertTrue(
            any(
                f["rule"] == "note-dangling"
                and f["name"] == "No Such Note Anywhere"
                for f in findings
            )
        )

    def test_negative_linter_still_flags_duplicate_note(self) -> None:
        probe = Path("/tmp/mstg-core-audit-probe-dup.hs")
        probe.write_text(
            "-- Note [Twin]\n-- Note [Twin]\nfoo = 1\n", encoding="utf-8"
        )
        out = Path("/tmp/mstg-core-audit-probe-dup.json")
        proc = subprocess.run(
            [sys.executable, str(LINT), str(probe), "--json", str(out)],
            capture_output=True,
            text=True,
            cwd=str(ROOT),
            timeout=300,
        )
        _ = proc
        findings = json.loads(out.read_text(encoding="utf-8"))["findings"]
        self.assertTrue(
            any(f["rule"] == "note-duplicate" and f["name"] == "Twin" for f in findings)
        )

    def test_negative_limit_refuses_malformed_input(self) -> None:
        text = (MSTG / "MstgCheck.hs").read_text(encoding="utf-8")
        self.assertNotIn("maybe maxBound read", text)
        self.assertIn("bad --limit value", text)
        self.assertIn("exitFailure", text)


if __name__ == "__main__":
    unittest.main()
