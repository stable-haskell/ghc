#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (linuxfresh75): clean-run evidence through the stage12 runner.

Pre-slice defect: the only path was the reusable incremental checkout,
whose additive sync + never-wiped dist-stage1 let stale sources/builds
masquerade as a clean stage1->stage2 run, and a sparse local tree
(sync unchecked, --skip-sync reuse) could hide partial sources.
Fix: ``--clean`` targets a new scoped remote checkout + receipt
(nothing deleted, incremental paths untouched), requires the full
local closure (frontend/src AND frontend/app included), refuses
--skip-sync, and fails closed remotely on an already-used fresh dir.

Triad: regression = clean shell/defaults scoped-new (absent before);
positive (+) = mocked end-to-end execute pass for clean + incremental;
negative (-) = default-dir reuse, sparse tree, --skip-sync all refuse.
All writes stay in temp dirs; no compilers/builds/network are invoked.
"""

from __future__ import annotations

import importlib.util, json, shutil, subprocess, tempfile, unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "scripts" / "run_goal0037_linux9_stage12.py"
spec = importlib.util.spec_from_file_location("linuxfresh75_stage12", DRIVER)
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)


def full_tree(root: Path) -> Path:
    for rel in mod.FRESH_REQUIRED_PATHS:
        p = root / rel
        if rel.endswith((".stage1", ".stage2")):
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(
                f"packages: {mod.REAL_STAGE_PACKAGES[0]}\n" + "".join(
                    f"  , {pkg}\n" for pkg in mod.REAL_STAGE_PACKAGES[1:]),
                encoding="utf-8")
        elif rel in mod.FRESH_REQUIRED_FILES:
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text("clean\n", encoding="utf-8")
        else:
            p.mkdir(parents=True, exist_ok=True)
    return root


def fake_run(calls: list):
    def run(argv, timeout_s):
        calls.append(list(argv))
        return subprocess.CompletedProcess(argv, 0, "", "")
    return run


class TestRegression(unittest.TestCase):
    def test_clean_surface_scoped_and_shell_guarded(self) -> None:
        args = mod.parse_args(["--clean"])
        self.assertTrue(args.clean)
        self.assertEqual(mod.resolve_remote_dir(None, True),
                         mod.REMOTE_DIR_CLEAN_DEFAULT)
        self.assertNotEqual(mod.REMOTE_DIR_CLEAN_DEFAULT, mod.REMOTE_DIR_DEFAULT)
        self.assertEqual(mod.resolve_remote_dir(None, False), mod.REMOTE_DIR_DEFAULT)
        self.assertEqual(mod.resolve_receipt_path(None, True, ROOT),
                         ROOT / mod.RECEIPT_CLEAN_DEFAULT)
        self.assertNotEqual(mod.RECEIPT_CLEAN_DEFAULT, mod.RECEIPT_DEFAULT)
        plain = mod.build_remote_shell(mod.REMOTE_DIR_DEFAULT)
        clean = mod.build_remote_shell(mod.REMOTE_DIR_CLEAN_DEFAULT, clean=True)
        mod.assert_text_clean(clean, "clean remote shell")
        self.assertNotIn("dist-stage1 .build/goal0037/dist-stage2", plain)
        for needle in ("test ! -e \"$d\"", "dist-stage1", "dist-stage2",
                       "make -f mk/goal0037-stage12.mk stage1 stage2",
                       "stage1-ghc-only", "--numeric-version", "provenance"):
            self.assertIn(needle, clean)


class TestPositive(unittest.TestCase):
    def test_plus_execute_clean_and_incremental_pass(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = full_tree(Path(tmp) / "repo")
            calls: list = []
            out = Path(tmp) / "clean-receipt.json"
            with mock.patch.object(mod, "REPO", repo), \
                    mock.patch.object(mod, "run_cmd", fake_run(calls)):
                rc = mod.execute(mod.parse_args(
                    ["--clean", "--out", str(out)]))
            self.assertEqual(rc, 0)
            # linuxclean79: reserve (mkdir, no -p) BEFORE sync+shell.
            self.assertEqual(len(calls), 3)
            self.assertIn(f"mkdir -- {mod.REMOTE_DIR_CLEAN_DEFAULT}",
                          calls[0][-1])
            self.assertNotIn("mkdir -p", calls[0][-1])
            self.assertIn(
                f"x86_64-linux-9:{mod.REMOTE_DIR_CLEAN_DEFAULT}/",
                calls[1][-1])
            self.assertIn("dist-stage1", calls[2][-1])
            receipt = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual((receipt["status"], receipt["mode"]),
                             ("pass", "clean-fresh"))
            self.assertEqual(receipt["remote_dir"], mod.REMOTE_DIR_CLEAN_DEFAULT)
            calls2: list = []
            out2 = Path(tmp) / "incr-receipt.json"
            with mock.patch.object(mod, "REPO", repo), \
                    mock.patch.object(mod, "run_cmd", fake_run(calls2)):
                rc2 = mod.execute(mod.parse_args(["--out", str(out2)]))
            self.assertEqual(rc2, 0)
            self.assertEqual(len(calls2), 2)  # incremental: sync+shell only
            self.assertTrue(all("mkdir --" not in argv[-1]
                                for argv in calls2))
            self.assertIn(f"x86_64-linux-9:{mod.REMOTE_DIR_DEFAULT}/",
                          calls2[0][-1])
            self.assertNotIn("fresh dir already used", calls2[1][-1])
            self.assertEqual(json.loads(out2.read_text())["mode"],
                             "incremental")


class TestNegative(unittest.TestCase):
    def test_minus_scoping_sparse_and_skip_sync_refused(self) -> None:
        with self.assertRaises(mod.OffloadError):
            mod.check_clean_remote_dir(mod.REMOTE_DIR_DEFAULT)
        with tempfile.TemporaryDirectory() as tmp:
            repo = full_tree(Path(tmp) / "repo")
            self.assertEqual(mod.find_missing_fresh_paths(repo), [])
            calls: list = []
            out = Path(tmp) / "fail-receipt.json"
            with mock.patch.object(mod, "REPO", repo), \
                    mock.patch.object(mod, "run_cmd", fake_run(calls)):
                rc_skip = mod.execute(mod.parse_args(
                    ["--clean", "--skip-sync", "--out", str(out)]))
            self.assertEqual(rc_skip, 1)
            shutil.rmtree(repo / "frontend" / "app")
            self.assertEqual(
                mod.find_missing_fresh_paths(repo),
                ["frontend/app/GhcJvm/Frontend/Driver.hs", "frontend/app"])
            with mock.patch.object(mod, "REPO", repo), \
                    mock.patch.object(mod, "run_cmd", fake_run(calls)):
                rc = mod.execute(mod.parse_args(
                    ["--clean", "--out", str(out)]))
            self.assertEqual(rc, 1)
            self.assertEqual(calls, [])  # refused before any sync/send
            receipt = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(receipt["status"], "fail")
            self.assertIn("frontend/app", receipt["error"])


if __name__ == "__main__":
    unittest.main()
