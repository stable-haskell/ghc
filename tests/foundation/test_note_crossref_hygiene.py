# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Regression tests for the WO-QUAL-004-NOTE-LINT clean-up.

Pins the repaired INV-QUAL-004 invariants: every ``Note [Title]`` in the
repaired modules is defined exactly once per file with all other mentions
in canonical ``See Note [Title]`` form (no ``note-duplicate`` findings),
and the STM entry-seq handler check is free of partial list functions
(no ``partial`` findings, ``endsOp`` instead of ``last``).

Triad coverage for the linter semantics themselves:
* regression: the exact repaired files stay clean;
* positive (+): a well-formed def + See-ref pair is accepted;
* negative (-): duplicate defs, partial functions, and dangling refs
  on synthetic inputs are all refused (flagged), so the regression leg
  cannot pass vacuously.
"""

import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

# Exact files repaired by WO-QUAL-004-NOTE-LINT (comment-only Note
# normalisation plus the endsOp totality fix).
REPAIRED = [
    "native-hs/ghcd/GreenCst.hs",
    "native-hs/ghcd/GhcdDapEngine.hs",
    "native-hs/ghcd/GhcdDapCheck.hs",
    "native-hs/ghcd/GhcdDapJson.hs",
    "native-hs/ghcd/GhcdLspCheck.hs",
    "native-hs/ghcd/GreenCstCorpusFuzzCheck.hs",
    "native-hs/ghcd/LspServer.hs",
    "native-hs/ghcd/SidecarShard.hs",
    "native-hs/hs-cpp/HsCppCheck.hs",
    "native-hs/hs-cpp/NativeHsCpp.hs",
    "native-hs/legacy-hi-projector/RealGhcHi.hs",
    "native-hs/legacy-hi-projector/WayDynShim.hs",
    "native-hs/stg-to-mstg/StgToMstg.hs",
    "native-hs/plan/ModuleStmEntrySeqHandlerCheck.hs",
]

PARTIAL_FREE = [
    "native-hs/plan/ModuleStmEntrySeqHandlerCheck.hs",
]


def _scan_abs(paths):
    roots = [REPO / p for p in paths]
    for root in roots:
        assert root.exists(), "repaired file missing: %s" % root
    findings, _notes = lint.lint_roots([str(r) for r in roots])
    return findings


def _scan_tree(files):
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        for rel, content in files.items():
            path = root / rel
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(content, encoding="utf-8")
        findings, _notes = lint.lint_roots([str(root)])
        return findings


class NoteCrossRefHygieneTest(unittest.TestCase):
    def test_repaired_files_have_no_note_duplicates(self):
        """Regression: one definition per Note title per repaired file."""
        findings = _scan_abs(REPAIRED)
        dups = [f for f in findings if f["rule"] == "note-duplicate"]
        self.assertEqual(
            [],
            ["%s:%s %s" % (f["path"], f["line"], f["message"]) for f in dups],
        )

    def test_repaired_check_has_no_partials(self):
        """Regression: the endsOp fix keeps the handler check partial-free."""
        findings = _scan_abs(PARTIAL_FREE)
        partials = [f for f in findings if f["rule"] == "partial"]
        self.assertEqual(
            [],
            ["%s:%s %s" % (f["path"], f["line"], f["message"]) for f in partials],
        )

    def test_new_total_terminal_note_is_wired(self):
        """Regression: the new Note has exactly one def; its See ref resolves."""
        path = REPO / "native-hs/plan/ModuleStmEntrySeqHandlerCheck.hs"
        defs, refs = lint.scan_notes(path, str(path.relative_to(REPO)), ".hs")
        title = "Total terminal-op checks"
        self.assertEqual(1, sum(1 for d in defs if d["title"] == title))
        self.assertTrue(any(r["title"] == title for r in refs))

    def test_wellformed_pair_is_accepted(self):
        """Positive (+): canonical def + See ref passes clean."""
        findings = _scan_tree(
            {
                "ok.hs": (
                    "-- Note [Solo]\n"
                    "-- ~~~~~~~~~~~\n"
                    "-- A single definition.\n"
                    "-- See Note [Solo].\n"
                    "x = take 1 [1]\n"
                )
            }
        )
        self.assertEqual([], findings)

    def test_defects_are_refused(self):
        """Negative (-): duplicate defs, partials, dangling refs all flagged."""
        findings = _scan_tree(
            {
                "bad.hs": (
                    "-- Note [Dup]\n"
                    "-- Note [Dup]\n"
                    "-- See Note [Ghost].\n"
                    "y = head [1]\n"
                )
            }
        )
        by_rule = {}
        for finding in findings:
            by_rule.setdefault(finding["rule"], []).append(finding)
        self.assertIn("note-duplicate", by_rule)
        self.assertIn("partial", by_rule)
        self.assertIn("note-dangling", by_rule)


if __name__ == "__main__":
    unittest.main()
