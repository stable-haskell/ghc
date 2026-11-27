# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Regression tests for the WO-QUAL-004-NOTE-LINT clean-up.

Pins the repaired INV-QUAL-004 invariants: every ``Note [Title]`` in the
repaired modules is defined exactly once per file with all other mentions
in canonical ``See Note [Title]`` form (no ``note-duplicate`` findings),
and the STM entry-seq handler check is free of partial list functions
(no ``partial`` findings, ``endsOp`` instead of ``last``).

Triad coverage for the linter semantics themselves:
* regression: the exact repaired files stay clean, every ``See Note``
  across the Lane 25 scope (``.hs``/``.java``/``.py``) resolves, and
  vendored ``oracle/`` excerpts stay excluded;
* positive (+): well-formed def + See-ref pairs are accepted in ``.hs``
  and ``.py``, and ``Note`` text inside Python strings never counts;
* negative (-): duplicate defs, partial functions, and dangling refs
  (including a synthetic ``See Note [Missing]``) on synthetic inputs
  are all refused (flagged) with exact file:line diagnostics, so the
  regression leg cannot pass vacuously.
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
    "native-hs/frontend-tools/HsCppCheck.hs",
    "native-hs/frontend-tools/NativeHsCpp.hs",
    "native-hs/mstg/RealGhcHi.hs",
    "native-hs/mstg/WayDynShim.hs",
    "native-hs/mstg/StgToMstg.hs",
    "native-hs/plan/ModuleStmEntrySeqHandlerCheck.hs",
]

PARTIAL_FREE = [
    "native-hs/plan/ModuleStmEntrySeqHandlerCheck.hs",
]

# Every file that carried a dangling ``See Note`` reference before Lane 25,
# plus the homes of the titles those references point at. The ``frontend/``
# entries matter: the ``PhaseHooks``/``PureTH``/``Export`` Notes live there,
# so a ``jvm/``-only scan used to report them as dangling.
NOTE_SCOPE = [
    "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
    "frontend/src/GhcJvm/Frontend/PureThSplice.hs",
    "frontend/src/GhcJvm/Frontend/Export.hs",
    "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java",
    "native-hs/mstg/StgToMstg.hs",
    "scripts/perf_dashboard.py",
    "scripts/render_project_dashboard.py",
    "scripts/ghc_jvm.py",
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

    def test_note_scope_has_no_dangling(self):
        """Regression: every See Note across the Lane 25 scope resolves."""
        findings = _scan_abs(NOTE_SCOPE)
        dangling = [f for f in findings if f["rule"] == "note-dangling"]
        self.assertEqual(
            [],
            ["%s:%s %s" % (f["path"], f["line"], f["message"]) for f in dangling],
        )

    def test_py_gate_note_is_wired(self):
        """Regression: the new gate Note has one def; both See refs resolve."""
        path = REPO / "scripts/perf_dashboard.py"
        defs, refs = lint.scan_notes(
            path, str(path.relative_to(REPO)), ".py"
        )
        title = "INV-TEST-004 gate"
        self.assertEqual(1, sum(1 for d in defs if d["title"] == title))
        self.assertEqual(2, sum(1 for r in refs if r["title"] == title))

    def test_python_pair_is_accepted(self):
        """Positive (+): a well-formed .py def + See ref pair passes clean."""
        findings = _scan_tree(
            {
                "ok.py": (
                    "# Note [Solo Py]\n"
                    "# ~~~~~~~~~~~~~~\n"
                    "# A single definition.\n"
                    "# See Note [Solo Py].\n"
                    "x = 1\n"
                )
            }
        )
        self.assertEqual([], findings)

    def test_python_strings_are_not_comments(self):
        """Positive (+): Note text inside Python strings never counts."""
        findings = _scan_tree(
            {
                "strs.py": (
                    'a = "See Note [Ghost In String]"\n'
                    "b = '''\n"
                    "Note [Block In String]\n"
                    "'''\n"
                    "# See Note [Ghost In String].\n"
                    "x = 1\n"
                )
            }
        )
        dangling = [f for f in findings if f["rule"] == "note-dangling"]
        self.assertEqual(1, len(dangling))
        self.assertEqual("Ghost In String", dangling[0]["name"])

    def test_synthetic_missing_ref_fails_closed(self):
        """Negative (-): a synthetic dangling See Note fails deterministically."""
        files = {"missing.py": "# See Note [Missing].\nx = 1\n"}

        def _normalized(findings):
            return sorted(
                (f["rule"], f["name"], f["line"], f["message"])
                for f in findings
            )

        first = _scan_tree(files)
        second = _scan_tree(files)
        dangling = [f for f in first if f["rule"] == "note-dangling"]
        self.assertEqual(1, len(dangling))
        self.assertEqual("Missing", dangling[0]["name"])
        self.assertEqual(1, dangling[0]["line"])
        self.assertIn("Missing", dangling[0]["message"])
        self.assertTrue(dangling[0]["path"].endswith("missing.py"))
        self.assertEqual(_normalized(first), _normalized(second))

    def test_oracle_evidence_is_excluded(self):
        """Regression: vendored oracle excerpts never count as dangling."""
        content = "-- See Note [Upstream Only].\nok = 1\n"
        findings = _scan_tree(
            {
                "oracle/0001/evidence/a.hs": content,
                "src/a.hs": content,
            }
        )
        dangling = [f for f in findings if f["rule"] == "note-dangling"]
        self.assertEqual(1, len(dangling))
        self.assertTrue(dangling[0]["path"].endswith("src/a.hs"))


if __name__ == "__main__":
    unittest.main()
