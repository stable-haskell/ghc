# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the upstream-rebase surface auditor (Lane 33).

The auditor (``scripts/audit_upstream_rebase_surface.py``) classifies every
GHC-touching customisation as ``ADDITIVE_NEW_MODULE`` (zero rebase conflict
risk), ``THIN_HOOK_SEAM`` (tiny isolated upstream hook call), or
``INVASIVE_PATCH`` (direct edits inside upstream GHC files, tracked with
exact file/hunk/line budgets), and ``--check`` enforces that the invasive
surface stays bounded and never grows silently.

Regression: the committed ``docs/reports/upstream-rebase-surface.json``
matches a live rescan byte-for-byte, ``--check`` exits 0 on the live repo,
and pinned semantic facts hold (the MSTG ``Execute.hs`` hook cutover is
thin, ``ghc.cabal.in`` is invasive, ``GHC.Core.Cas.SemHash`` is additive,
the ``Ghcd`` row is all zeros).

Positive (+): an empty tree scans to a zero surface; an additive-only tree
(``GhcJvm.*`` / ``GHC.*`` / plugin / adapter sources) yields zero invasive
items; a small addition-only hook-mentioning patch classifies as
``THIN_HOOK_SEAM``; boundary shapes (exactly ``THIN_MAX_ADDED`` lines is
thin, one more is invasive; budgets exactly at cap pass ``--check``).

Negative (-): a synthetic oversized invasive patch (file count and added
lines over budget) fails ``--check`` deterministically with a budget
message; a corrupt patch with no diff headers fails closed via
``unparsed_patch_files`` instead of inventing a surface; a tampered report
fails ``--check`` with a drift message.
"""

from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
AUDIT_REL = "audit_upstream_rebase_surface"
REPORT_REL = Path("docs/reports/upstream-rebase-surface.json")


def _load(name=AUDIT_REL):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod  # dataclasses need a registered module
    spec.loader.exec_module(mod)
    return mod


audit = _load()

MSTG_PATCH = "patches/ghc-9.14-mstg-driver/0001-driver-pipeline-mstg-cutover.patch"


def write_tree(root: Path, files: dict[str, str]) -> None:
    for rel, content in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


def build_patch(entries: list[tuple[str, list[str], list[str]]]) -> str:
    """Minimal unified diff. Each entry: (upstream path, added, removed)."""
    out: list[str] = []
    for path, added, removed in entries:
        out.append(f"diff --git a/{path} b/{path}")
        out.append(f"--- a/{path}")
        out.append(f"+++ b/{path}")
        out.append("@@ -1,4 +1,4 @@")
        out.append(" context line")
        for line in removed:
            out.append(f"-{line}")
        for line in added:
            out.append(f"+{line}")
        out.append(" trailing context")
    return "\n".join(out) + "\n"


def hook_patch(path: str, n_added: int) -> str:
    added = ["-- call runPhaseHook here"] + [f"-- filler {i}" for i in range(n_added - 1)]
    return build_patch([(path, added, [])])


def run_audit(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(SCRIPTS / (AUDIT_REL + ".py")), *args],
        capture_output=True,
        text=True,
        cwd=str(REPO),
    )


def by_path(items: list) -> dict:
    return {(i.path, i.source or ""): i for i in items}


class RegressionTest(unittest.TestCase):
    def test_committed_report_in_sync_with_rescan(self):
        committed = json.loads((REPO / REPORT_REL).read_text(encoding="utf-8"))
        self.assertEqual(audit.build_report(REPO), committed)

    def test_live_check_exits_zero(self):
        proc = run_audit("--check")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("rebase surface OK", proc.stdout)

    def test_pinned_summary_counts(self):
        committed = json.loads((REPO / REPORT_REL).read_text(encoding="utf-8"))
        self.assertEqual(
            committed["summary"],
            {
                "additive_new_module": 22,
                "thin_hook_seam": 13,
                "invasive_patch_files": 19,
                "invasive_hunks": 42,
                "invasive_added": 246,
                "invasive_removed": 29,
                "total_items": 54,
            },
        )

    def test_pinned_semantic_facts(self):
        committed = json.loads((REPO / REPORT_REL).read_text(encoding="utf-8"))
        items = {(i["path"], i["source"]): i for i in committed["items"]}
        thin_exec = items[("compiler/GHC/Driver/Pipeline/Execute.hs", MSTG_PATCH)]
        self.assertEqual(thin_exec["class"], "THIN_HOOK_SEAM")
        self.assertEqual(thin_exec["subsystem"], "Mstg")
        invasive = [i for i in committed["items"] if i["path"] == "compiler/ghc.cabal.in"]
        self.assertEqual(len(invasive), 1)
        self.assertEqual(invasive[0]["class"], "INVASIVE_PATCH")
        additive = [
            i
            for i in committed["items"]
            if i["path"] == "native-hs/core-sem-cas/GHC/Core/Cas/SemHash.hs"
        ]
        self.assertEqual(len(additive), 1)
        self.assertEqual(additive[0]["class"], "ADDITIVE_NEW_MODULE")
        self.assertEqual(additive[0]["subsystem"], "CAS")
        self.assertEqual(
            committed["subsystems"]["Ghcd"],
            {
                "additive_new_module": 0,
                "thin_hook_seam": 0,
                "invasive_files": 0,
                "invasive_hunks": 0,
                "invasive_added": 0,
                "invasive_removed": 0,
            },
        )
        self.assertEqual(
            committed["subsystems"]["Mstg"]["invasive_files"], 3,
            "MSTG cutover must stay at 3 invasive files, never grow silently",
        )


class PositiveTest(unittest.TestCase):
    def test_empty_tree_zero_surface(self):
        with tempfile.TemporaryDirectory() as tmp:
            items, unparsed = audit.scan_root(Path(tmp))
            self.assertEqual(items, [])
            self.assertEqual(unparsed, [])
            report = audit.build_report(Path(tmp))
            self.assertEqual(report["summary"]["total_items"], 0)
            self.assertEqual(audit.check_budgets(report), [])

    def test_additive_only_tree(self):
        files = {
            "frontend/src/GhcJvm/Frontend/Thing.hs": (
                "-- SPDX-License-Identifier: Apache-2.0\nmodule GhcJvm.Frontend.Thing where\n"
            ),
            "native-hs/widget/GHC/Widget/Hash.hs": (
                "-- SPDX-License-Identifier: Apache-2.0\nmodule GHC.Widget.Hash where\n"
            ),
            "patches/ghc/plugin/Ac9Probe.hs": "-- probe\n",
            "patches/ghc/adapter/probe.py": "# probe\n",
            "patches/ghc/sentinel/observe.py": "# probe\n",
            "patches/ghc/identity/identity.py": "# probe\n",
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            items, unparsed = audit.scan_root(root)
            self.assertEqual(unparsed, [])
            self.assertTrue(items)
            for item in items:
                self.assertEqual(item.klass, "ADDITIVE_NEW_MODULE", item.path)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["invasive_patch_files"], 0)
            self.assertEqual(audit.check_budgets(report), [])

    def test_small_hook_patch_is_thin(self):
        files = {
            "patches/x/0001-hook.patch": hook_patch("compiler/GHC/Driver/Pipeline/Exec.hs", 5),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            items, unparsed = audit.scan_root(root)
            self.assertEqual(unparsed, [])
            self.assertEqual(len(items), 1)
            self.assertEqual(items[0].klass, "THIN_HOOK_SEAM")
            self.assertEqual(items[0].hunks, 1)
            self.assertEqual(items[0].added, 5)
            self.assertEqual(items[0].removed, 0)
            self.assertEqual(audit.check_budgets(audit.build_report(root)), [])

    def test_thin_boundary_exact_shape(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, {"patches/t.patch": hook_patch("compiler/A.hs", audit.THIN_MAX_ADDED)})
            items, _ = audit.scan_root(root)
            self.assertEqual(items[0].klass, "THIN_HOOK_SEAM")
            write_tree(root, {"patches/t.patch": hook_patch("compiler/A.hs", audit.THIN_MAX_ADDED + 1)})
            items, _ = audit.scan_root(root)
            self.assertEqual(items[0].klass, "INVASIVE_PATCH")

    def test_budgets_exactly_at_cap_pass(self):
        report = {
            "summary": {
                "invasive_patch_files": audit.MAX_INVASIVE_FILES,
                "invasive_hunks": audit.MAX_INVASIVE_HUNKS,
                "invasive_added": audit.MAX_INVASIVE_ADDED,
                "invasive_removed": audit.MAX_INVASIVE_REMOVED,
            },
            "budgets": {
                "max_invasive_files": audit.MAX_INVASIVE_FILES,
                "max_invasive_hunks": audit.MAX_INVASIVE_HUNKS,
                "max_invasive_added": audit.MAX_INVASIVE_ADDED,
                "max_invasive_removed": audit.MAX_INVASIVE_REMOVED,
            },
            "unparsed_patch_files": [],
        }
        self.assertEqual(audit.check_budgets(report), [])

    def test_tmp_check_roundtrip_passes(self):
        files = {
            "frontend/src/GhcJvm/Frontend/Thing.hs": "module GhcJvm.Frontend.Thing where\n",
            "patches/x/0001-hook.patch": hook_patch("compiler/GHC/Driver/Pipeline/Exec.hs", 5),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = str(root / "surface.json")
            self.assertEqual(run_audit("--root", str(root), "--report", report, "--write").returncode, 0)
            proc = run_audit("--root", str(root), "--report", report, "--check")
            self.assertEqual(proc.returncode, 0, proc.stderr)


class NegativeTest(unittest.TestCase):
    def test_oversized_file_count_fails_check(self):
        entries = [
            (f"compiler/GHC/Mod{i}.hs", ["-- big change"] * 20, ["old line"])
            for i in range(audit.MAX_INVASIVE_FILES + 1)
        ]
        files = {"patches/big/0001-big.patch": build_patch(entries)}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = str(root / "surface.json")
            self.assertEqual(run_audit("--root", str(root), "--report", report, "--write").returncode, 0)
            proc = run_audit("--root", str(root), "--report", report, "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("budget violated", proc.stderr)
            self.assertIn("invasive files", proc.stderr)

    def test_oversized_added_lines_fails_check(self):
        entries = [("compiler/GHC/Big.hs", ["-- big"] * (audit.MAX_INVASIVE_ADDED + 1), [])]
        files = {"patches/big/0001-big.patch": build_patch(entries)}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = str(root / "surface.json")
            self.assertEqual(run_audit("--root", str(root), "--report", report, "--write").returncode, 0)
            proc = run_audit("--root", str(root), "--report", report, "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("budget violated", proc.stderr)
            self.assertIn("invasive added lines", proc.stderr)

    def test_corrupt_patch_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, {"patches/x/0001-broken.patch": "this is not a diff\n--- separator\n"})
            items, unparsed = audit.scan_root(root)
            self.assertEqual(items, [])
            self.assertEqual(unparsed, ["patches/x/0001-broken.patch"])
            report = audit.build_report(root)
            problems = audit.check_budgets(report)
            self.assertEqual(len(problems), 1)
            self.assertIn("unparsed patch", problems[0])

    def test_binary_patch_fails_closed_without_crash(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / "patches/x/0001-bin.patch"
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(b"\x00\x01\x02diff --git binary garbage\xff\xfe")
            items, unparsed = audit.scan_root(root)
            self.assertEqual(items, [])
            self.assertEqual(unparsed, ["patches/x/0001-bin.patch"])

    def test_tampered_report_fails_check_with_drift(self):
        files = {
            "frontend/src/GhcJvm/Frontend/Thing.hs": "module GhcJvm.Frontend.Thing where\n",
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = root / "surface.json"
            self.assertEqual(
                run_audit("--root", str(root), "--report", str(report), "--write").returncode, 0
            )
            doc = json.loads(report.read_text(encoding="utf-8"))
            doc["summary"]["additive_new_module"] += 100
            report.write_text(json.dumps(doc, indent=2) + "\n", encoding="utf-8")
            proc = run_audit("--root", str(root), "--report", str(report), "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("drift", proc.stderr)


if __name__ == "__main__":
    unittest.main()
