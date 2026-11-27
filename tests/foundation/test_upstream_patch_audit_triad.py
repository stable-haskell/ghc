# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the patch-queue & hunk risk scanner (Slice 3).

The auditor (``scripts/audit_upstream_rebase_surface.py``) parses every
unified diff under ``patches/ghc/`` (all ``---``/``+++``/``@@`` hunks with
old-file line ranges, per-file net added/deleted lines, hook-seam vs
core-edit classification), detects overlapping line ranges and multi-patch
contention on one upstream file, forbidden core GHC patch creep, and
patches missing rationale headers. ``--patch-audit`` runs the slice live
and ``--check`` fails closed on any finding; the structured
``patch_queue_audit`` section is recorded in
``docs/reports/upstream-rebase-surface.json``.

Regression: the committed report carries a ``patch_queue_audit`` section
equal to a live rescan, the empty live queue scans clean, and both
``--patch-audit`` and ``--check`` exit 0 on the live repo (the latter
announces the patch-queue verdict).

Positive (+): a documented single hook-seam patch scans clean with exact
hunk/added/removed counts and hook-only classification; disjoint patches on
different files stay clean; a non-forbidden core edit is classified (not
refused); a git-format-patch mbox trailer is skipped, not miscounted; a
zero-count pure-addition hunk parses to a point interval; a clean queue
round-trips through ``--write``/``--check``.

Negative (-): overlapping hunks from two patches on one file fail with an
overlap message; disjoint hunks from two patches on one file fail with a
contention message; a forbidden core-GHC file hit fails; a headerless patch
fails as undocumented; diff-less, bad-header, bad-hunk, illegal-body-line,
and NUL-byte patches fail closed as malformed; a tampered
``patch_queue_audit`` section fails ``--check`` with drift.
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

HEADER = (
    "From: Moritz Angermann <moritz@zw3rk.com>\n"
    "Subject: [PATCH] hook seam probe\n"
    "\n"
    "Rationale: install a tiny hook call so the rebase stays additive.\n"
    "\n"
)

HOOK_FILE = "compiler/GHC/Driver/Hooks/Probe.hs"
CORE_FILE = "compiler/GHC/Driver/Pipeline/Execute.hs"
FORBIDDEN_FILE = "compiler/GHC/Stg/Syntax.hs"


def write_tree(root: Path, files: dict[str, str]) -> None:
    for rel, content in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


def queue_patch(header: str, hunks: list[tuple[str, int, int, int, int, list[str], list[str]]]) -> str:
    """Render a queue patch. Each hunk: (file, old_start, old_count,
    new_start, new_count, added, removed)."""
    out: list[str] = [header.rstrip("\n")] if header else []
    seen: set[str] = set()
    for path, old_start, old_count, new_start, new_count, added, removed in hunks:
        if path not in seen:
            out.append(f"diff --git a/{path} b/{path}")
            out.append(f"--- a/{path}")
            out.append(f"+++ b/{path}")
            seen.add(path)
        out.append(f"@@ -{old_start},{old_count} +{new_start},{new_count} @@")
        out.append(" context line")
        for line in removed:
            out.append(f"-{line}")
        for line in added:
            out.append(f"+{line}")
        out.append(" trailing context")
    return "\n".join(out) + "\n"


def run_audit(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(SCRIPTS / (AUDIT_REL + ".py")), *args],
        capture_output=True,
        text=True,
        cwd=str(REPO),
    )


class RegressionTest(unittest.TestCase):
    def test_committed_report_carries_live_patch_queue_audit(self):
        committed = json.loads((REPO / REPORT_REL).read_text(encoding="utf-8"))
        self.assertEqual(committed["version"], 3)
        live = audit.build_patch_queue_audit(REPO)
        self.assertEqual(committed["patch_queue_audit"], live)
        self.assertEqual(live["status"], "clean")
        self.assertEqual(live["patch_files"], [])
        self.assertEqual(live["malformed_patches"], [])
        self.assertEqual(live["undocumented_patches"], [])

    def test_live_patch_audit_exits_zero(self):
        proc = run_audit("--patch-audit")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("patch queue clean", proc.stdout)

    def test_live_check_announces_patch_queue(self):
        proc = run_audit("--check")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("patch queue OK", proc.stdout)


class PositiveTest(unittest.TestCase):
    def test_clean_single_hook_patch(self):
        files = {
            "patches/ghc/0001-hook.patch": queue_patch(
                HEADER, [(HOOK_FILE, 10, 3, 10, 5, ["-- hook call", "-- more"], [])]
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(section["status"], "clean")
            self.assertEqual(section["patch_files"], ["patches/ghc/0001-hook.patch"])
            self.assertEqual(section["files_touched"], 1)
            self.assertEqual(section["total_hunks"], 1)
            self.assertEqual(section["total_added"], 2)
            self.assertEqual(section["total_removed"], 0)
            self.assertEqual(section["hook_only_files"], [HOOK_FILE])
            self.assertEqual(section["core_edit_files"], [])
            self.assertEqual(section["per_patch"][0]["documented"], True)
            self.assertEqual(section["per_patch"][0]["hook_only"], [HOOK_FILE])
            self.assertEqual(audit.check_patch_queue_audit(section), [])

    def test_disjoint_patches_on_different_files_stay_clean(self):
        files = {
            "patches/ghc/0001-a.patch": queue_patch(
                HEADER, [(HOOK_FILE, 10, 3, 10, 4, ["-- hook a"], [])]
            ),
            "patches/ghc/0002-b.patch": queue_patch(
                HEADER, [(CORE_FILE, 10, 3, 10, 4, ["-- core b"], ["old line"])]
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(section["status"], "clean")
            self.assertEqual(section["files_touched"], 2)
            self.assertEqual(section["core_edit_files"], [CORE_FILE])
            self.assertEqual(audit.check_patch_queue_audit(section), [])

    def test_non_forbidden_core_edit_is_classified_not_refused(self):
        files = {
            "patches/ghc/0001-core.patch": queue_patch(
                HEADER, [(CORE_FILE, 20, 2, 20, 3, ["-- tweak"], [])]
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(section["status"], "clean")
            self.assertEqual(section["forbidden_core_hits"], [])
            self.assertEqual(section["per_patch"][0]["core_edits"], [CORE_FILE])

    def test_mbox_trailer_skipped_not_miscounted(self):
        body = queue_patch(HEADER, [(HOOK_FILE, 10, 3, 10, 4, ["-- hook"], [])])
        body += "-- \n2.47.0\n"
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, {"patches/ghc/0001-hook.patch": body})
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(section["malformed_patches"], [])
            self.assertEqual(section["total_removed"], 0)
            self.assertEqual(section["status"], "clean")

    def test_zero_count_hunk_is_point_interval(self):
        parsed = audit.parse_queue_patch(
            queue_patch(HEADER, [(HOOK_FILE, 5, 0, 6, 3, ["-- a", "-- b", "-- c"], [])]).encode()
        )
        self.assertEqual(parsed["errors"], [])
        hunk = parsed["files"][HOOK_FILE]["hunks"][0]
        self.assertEqual((hunk["old_start"], hunk["old_count"]), (5, 0))
        self.assertEqual(audit._hunk_interval(5, 0), (5, 6))

    def test_tmp_check_roundtrip_with_clean_queue(self):
        files = {
            "frontend/src/GhcJvm/Frontend/Thing.hs": "module GhcJvm.Frontend.Thing where\n",
            "patches/ghc/0001-hook.patch": queue_patch(
                HEADER, [(HOOK_FILE, 10, 3, 10, 5, ["-- hook call", "-- more"], [])]
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = str(root / "surface.json")
            self.assertEqual(run_audit("--root", str(root), "--report", report, "--write").returncode, 0)
            proc = run_audit("--root", str(root), "--report", report, "--check")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("patch queue OK", proc.stdout)


class NegativeTest(unittest.TestCase):
    def test_overlapping_hunks_fail_with_overlap(self):
        files = {
            "patches/ghc/0001-a.patch": queue_patch(
                HEADER, [(CORE_FILE, 10, 8, 10, 9, ["-- change a"], [])]
            ),
            "patches/ghc/0002-b.patch": queue_patch(
                HEADER, [(CORE_FILE, 14, 8, 14, 9, ["-- change b"], [])]
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(len(section["overlapping_contentions"]), 1)
            entry = section["overlapping_contentions"][0]
            self.assertEqual(entry["file"], CORE_FILE)
            self.assertEqual(section["status"], "attention")
            problems = audit.check_patch_queue_audit(section)
            self.assertTrue(any("overlap" in p for p in problems))
            proc = run_audit("--root", str(root), "--patch-audit")
            self.assertNotEqual(proc.returncode, 0)
            report = str(root / "surface.json")
            self.assertEqual(run_audit("--root", str(root), "--report", report, "--write").returncode, 0)
            proc = run_audit("--root", str(root), "--report", report, "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("patch-queue violated", proc.stderr)
            self.assertIn("overlap", proc.stderr)

    def test_disjoint_multi_patch_same_file_fails_with_contention(self):
        files = {
            "patches/ghc/0001-a.patch": queue_patch(
                HEADER, [(CORE_FILE, 10, 3, 10, 4, ["-- change a"], [])]
            ),
            "patches/ghc/0002-b.patch": queue_patch(
                HEADER, [(CORE_FILE, 100, 3, 100, 4, ["-- change b"], [])]
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(section["overlapping_contentions"], [])
            self.assertEqual(len(section["multi_patch_files"]), 1)
            problems = audit.check_patch_queue_audit(section)
            self.assertTrue(any("contention" in p for p in problems))

    def test_forbidden_core_creep_fails(self):
        files = {
            "patches/ghc/0001-creep.patch": queue_patch(
                HEADER, [(FORBIDDEN_FILE, 10, 2, 10, 3, ["-- creep"], [])]
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(len(section["forbidden_core_hits"]), 1)
            problems = audit.check_patch_queue_audit(section)
            self.assertTrue(any("forbidden core" in p for p in problems))
            self.assertNotEqual(run_audit("--root", str(root), "--patch-audit").returncode, 0)

    def test_headerless_patch_fails_as_undocumented(self):
        files = {
            "patches/ghc/0001-bare.patch": queue_patch(
                "", [(HOOK_FILE, 10, 3, 10, 4, ["-- hook"], [])]
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(section["undocumented_patches"], ["patches/ghc/0001-bare.patch"])
            problems = audit.check_patch_queue_audit(section)
            self.assertTrue(any("undocumented" in p for p in problems))
            self.assertNotEqual(run_audit("--root", str(root), "--patch-audit").returncode, 0)

    def test_diffless_prose_fails_closed_as_malformed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, {"patches/ghc/0001-prose.patch": "just some notes\nno diff here\n"})
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(len(section["malformed_patches"]), 1)
            problems = audit.check_patch_queue_audit(section)
            self.assertTrue(any("malformed" in p for p in problems))

    def test_bad_hunk_header_fails_closed(self):
        body = (
            HEADER + f"diff --git a/{HOOK_FILE} b/{HOOK_FILE}\n"
            f"--- a/{HOOK_FILE}\n+++ b/{HOOK_FILE}\n@@ broken @@\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, {"patches/ghc/0001-bad.patch": body})
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(len(section["malformed_patches"]), 1)
            self.assertIn("malformed hunk header", section["malformed_patches"][0]["errors"][0])

    def test_illegal_body_line_fails_closed(self):
        body = (
            HEADER + f"diff --git a/{HOOK_FILE} b/{HOOK_FILE}\n"
            f"--- a/{HOOK_FILE}\n+++ b/{HOOK_FILE}\n@@ -10,3 +10,4 @@\n"
            " context line\n??? garbage\n+-- hook\n trailing context\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, {"patches/ghc/0001-bad.patch": body})
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(len(section["malformed_patches"]), 1)
            problems = audit.check_patch_queue_audit(section)
            self.assertTrue(any("malformed" in p for p in problems))

    def test_nul_bytes_fail_closed_without_crash(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / "patches/ghc/0001-bin.patch"
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(b"\x00\x01diff --git binary\xff\xfe")
            section = audit.build_patch_queue_audit(root)
            self.assertEqual(len(section["malformed_patches"]), 1)

    def test_tampered_queue_section_fails_check_with_drift(self):
        files = {
            "patches/ghc/0001-hook.patch": queue_patch(
                HEADER, [(HOOK_FILE, 10, 3, 10, 4, ["-- hook"], [])]
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = root / "surface.json"
            self.assertEqual(
                run_audit("--root", str(root), "--report", str(report), "--write").returncode, 0
            )
            doc = json.loads(report.read_text(encoding="utf-8"))
            doc["patch_queue_audit"]["status"] = "tampered"
            report.write_text(json.dumps(doc, indent=2) + "\n", encoding="utf-8")
            proc = run_audit("--root", str(root), "--report", str(report), "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("drift", proc.stderr)


if __name__ == "__main__":
    unittest.main()
