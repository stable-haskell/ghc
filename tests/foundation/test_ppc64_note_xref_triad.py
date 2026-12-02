#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the PowerPC64 `See Note` cross-reference audit.

Regression: the four wrapped ``See Note`` continuations in
``native-hs/codegen/Ppc64BinaryEncode.hs`` (GOT PCREL34 large model, VSX
byte permute, ELFv2 variadic save area, LI/ORI/SLD materialisation,
shift-amount scratch, PC-relative prefixed loads) must keep the wrapped
``See Note [Title]`` form. The pre-fix text used bare ``Note [Title]``
continuations, which the note cross-reference audit cannot resolve to a
definition on the referenced line.

Positive (+): ``scripts/lint_ghc_quality.py`` reports ``note-dangling=0``
and ``note-duplicate=0`` over all four ``native-hs/codegen/Ppc64*.hs``
modules, and ``Ppc64SimOracle.hs`` uses the total
``take (length sizes) (scanl (+) 0 sizes)`` prefix instead of the partial
``init`` (guarded but still an INV-QUAL-004 landmine).

Negative (-): a synthetic module with a dangling ``See Note`` is flagged
``note-dangling`` (fail-closed refusal, exit 1 under ``--check``), a
synthetic duplicate ``Note`` definition is flagged ``note-duplicate``,
and reintroducing the partial ``init`` spelling is flagged ``partial``.
"""
from __future__ import annotations

import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
LINT = REPO_ROOT / "scripts" / "lint_ghc_quality.py"
CODEGEN = REPO_ROOT / "native-hs" / "codegen"
PPC64_FILES = [
    CODEGEN / "Ppc64BinaryEncode.hs",
    CODEGEN / "Ppc64Elf64Writer.hs",
    CODEGEN / "Ppc64NcgCheck.hs",
    CODEGEN / "Ppc64SimOracle.hs",
]

# (relative path, Note title) pairs whose wrapped ``See Note`` form is the
# regression pin: pre-fix these lines read ``-- <tail> Note [T]`` without
# the ``See`` verb, so the reference scanner missed them.
WRAPPED_SEE_NOTES = [
    ("native-hs/codegen/Ppc64BinaryEncode.hs", "PowerPC64 GOT PCREL34 large model"),
    ("native-hs/codegen/Ppc64BinaryEncode.hs", "PowerPC64 VSX byte permute"),
    ("native-hs/codegen/Ppc64BinaryEncode.hs", "PowerPC64 ELFv2 variadic save area"),
    ("native-hs/codegen/Ppc64BinaryEncode.hs", "PowerPC64 LI/ORI/SLD materialisation"),
    ("native-hs/codegen/Ppc64BinaryEncode.hs", "PowerPC64 shift-amount scratch"),
    ("native-hs/codegen/Ppc64BinaryEncode.hs", "PowerPC64 PC-relative prefixed loads and stores"),
]


def run_lint_json(paths: list[Path], cwd: Path | None = None) -> dict:
    with tempfile.NamedTemporaryFile(suffix=".json", delete=False) as tmp:
        out = tmp.name
    try:
        proc = subprocess.run(
            ["python3", str(LINT), "--json", out, "--",
             *(str(p) for p in paths)],
            capture_output=True,
            text=True,
            timeout=180,
            cwd=str(cwd or REPO_ROOT),
        )
        assert proc.returncode == 0 or "ghc-quality:" in proc.stdout, proc.stderr[-2000:]
        with open(out, encoding="utf-8") as fh:
            return json.load(fh)
    finally:
        try:
            os.unlink(out)
        except OSError:
            pass


def run_lint_check(paths: list[Path], cwd: Path | None = None) -> int:
    proc = subprocess.run(
        ["python3", str(LINT), "--check", "--", *(str(p) for p in paths)],
        capture_output=True,
        text=True,
        timeout=180,
        cwd=str(cwd or REPO_ROOT),
    )
    return proc.returncode


def findings_by_rule(report: dict, rule: str) -> list[dict]:
    return [f for f in report.get("findings", []) if f.get("rule") == rule]


class TestPpc64NoteXrefTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.report = run_lint_json(PPC64_FILES)

    def test_regression_wrapped_see_notes_present(self) -> None:
        """Pre-fix bare ``Note [T]`` continuations are now ``See Note``."""
        for rel, title in WRAPPED_SEE_NOTES:
            text = (REPO_ROOT / rel).read_text(encoding="utf-8")
            wrapped = [
                line for line in text.splitlines()
                if line.lstrip().startswith("--")
                and ("See Note [%s]" % title) in line
            ]
            self.assertTrue(
                wrapped,
                "missing wrapped See Note [%s] in %s" % (title, rel),
            )

    def test_positive_note_graph_clean(self) -> None:
        """note-dangling=0 and note-duplicate=0 over the Ppc64 modules."""
        stats = self.report.get("notes", {})
        self.assertEqual(stats.get("dangling", -1), 0, self.report.get("summary"))
        self.assertEqual(findings_by_rule(self.report, "note-dangling"), [])
        self.assertEqual(findings_by_rule(self.report, "note-duplicate"), [])

    def test_positive_no_partial_init(self) -> None:
        """The ``init`` landmine is replaced by a total prefix take."""
        text = (CODEGEN / "Ppc64SimOracle.hs").read_text(encoding="utf-8")
        self.assertIn("take (length sizes) (scanl (+) 0 sizes)", text)
        self.assertEqual(findings_by_rule(self.report, "partial"), [])

    def test_negative_dangling_ref_fails_closed(self) -> None:
        """A dangling ``See Note`` is flagged and ``--check`` exits 1."""
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "Dangling.hs"
            mod.write_text(
                "-- Note [Existing target]:\n"
                "-- Real definition body.\n"
                "module Dangling where\n"
                "-- (See Note [Existing target]).\n"
                "-- (See Note [PowerPC64 No Such Note Anywhere]).\n",
                encoding="utf-8",
            )
            report = run_lint_json([mod])
            dangling = findings_by_rule(report, "note-dangling")
            self.assertEqual(len(dangling), 1)
            self.assertEqual(dangling[0]["name"], "PowerPC64 No Such Note Anywhere")
            self.assertNotEqual(run_lint_check([mod]), 0)

    def test_negative_duplicate_note_rejected(self) -> None:
        """A same-file duplicate ``Note`` definition is flagged."""
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "Dup.hs"
            mod.write_text(
                "-- Note [Dup target]:\n"
                "-- First definition.\n"
                "-- Note [Dup target]:\n"
                "-- Second definition.\n"
                "module Dup where\n",
                encoding="utf-8",
            )
            report = run_lint_json([mod])
            self.assertEqual(len(findings_by_rule(report, "note-duplicate")), 1)

    def test_negative_partial_init_flagged(self) -> None:
        """Reintroducing the ``init`` spelling trips the partial gate."""
        with tempfile.TemporaryDirectory() as tmp:
            mod = Path(tmp) / "Partial.hs"
            mod.write_text(
                "module Partial where\n"
                "starts :: [Int] -> [Int]\n"
                "starts sizes = init (scanl (+) 0 sizes)\n",
                encoding="utf-8",
            )
            report = run_lint_json([mod])
            partials = findings_by_rule(report, "partial")
            self.assertTrue(any(p["name"] == "init" for p in partials))


if __name__ == "__main__":
    unittest.main()
