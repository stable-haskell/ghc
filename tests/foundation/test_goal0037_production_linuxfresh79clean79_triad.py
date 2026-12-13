#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (linuxclean79, slot fresh79): exclusive clean reservation.

Pre-slice defects (stagepath78): ``--clean`` only refused the one
incremental directory, so a previously synced scoped dir was reused
(stale sources as fake clean evidence); ``flake.nix``/``flake.lock``
were absent from the fresh closure while the bare-PATH branch runs
``nix develop``; ``.exists()`` checks let a missing ``Driver.hs``
pass. Fix: require both flake files + actual ``Driver.hs`` as real
files, bound the remote dir under ``/build/`` (no traversal/dot/
whitespace/metachar), reserve via run_remote ``mkdir -- <dir>``
(no ``-p``, bounded) BEFORE rsync, failing closed. Incremental
behaviour unchanged. Triad: regression = exact payload/order;
positive (+) = mocked reserve->sync->build, check-only/incremental
reserve nothing; negative (-) = mkdir rc!=0, missing flake.lock,
flake.nix as dir, missing Driver.hs, traversal dirs refuse with
no sync/build sent. Remote mocked; writes only in temp dirs.
"""
from __future__ import annotations
import importlib.util, json, subprocess, tempfile, unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "scripts" / "run_goal0037_linux9_stage12.py"
spec = importlib.util.spec_from_file_location("linuxclean79_stage12", DRIVER)
mod = importlib.util.module_from_spec(spec); spec.loader.exec_module(mod)
DRIVER_HS = "frontend/app/GhcJvm/Frontend/Driver.hs"


def full_tree(root: Path) -> Path:
    pkgs = "".join(f"  , {p}\n" for p in mod.REAL_STAGE_PACKAGES)
    for rel in mod.FRESH_REQUIRED_PATHS:
        p = root / rel
        if rel.endswith((".stage1", ".stage2")):
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(f"packages: {mod.REAL_STAGE_PACKAGES[0]}\n{pkgs}")
        elif rel in mod.FRESH_REQUIRED_FILES:
            p.parent.mkdir(parents=True, exist_ok=True); p.write_text("clean\n")
        else:
            p.mkdir(parents=True, exist_ok=True)
    return root


def fake_run(calls: list, mkdir_rc: int = 0):
    def run(argv, timeout_s):
        calls.append(list(argv))
        rc = mkdir_rc if argv[-1].startswith("mkdir") else 0
        return subprocess.CompletedProcess(argv, rc, "", "")
    return run


def kinds(calls: list) -> list[str]:
    return ["mkdir" if a[-1].startswith("mkdir")
            else "sync" if "--rsync" in a else "build" for a in calls]


class TestRegression(unittest.TestCase):
    def test_reserve_payload_exact_and_bounded(self) -> None:
        calls: list = []
        with mock.patch.object(mod, "run_cmd", fake_run(calls)):
            proc = mod.reserve_clean_remote_dir(
                mod.CANONICAL_HOST, mod.REMOTE_DIR_CLEAN_DEFAULT, 60)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(len(calls), 1)
        self.assertEqual(calls[0][-2], mod.CANONICAL_HOST)
        self.assertEqual(calls[0][-1], f"mkdir -- {mod.REMOTE_DIR_CLEAN_DEFAULT}\n")
        self.assertNotIn("-p", calls[0][-1].split())
        self.assertEqual(calls[0][1:3], ["--timeout", "60"])
        self.assertEqual(mod.REMOTE_DIR_CLEAN_DEFAULT, "/build/jvm-ghc-linux9-clean-fresh75")
        self.assertEqual(mod.REMOTE_DIR_DEFAULT, "/build/jvm-ghc-linux9-clean")


class TestPositive(unittest.TestCase):
    def test_plus_clean_reserves_before_sync_and_builds(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = full_tree(Path(tmp) / "repo"); calls: list = []
            out = Path(tmp) / "clean.json"
            with mock.patch.object(mod, "REPO", repo), \
                    mock.patch.object(mod, "run_cmd", fake_run(calls)):
                rc = mod.execute(mod.parse_args(["--clean", "--out", str(out)]))
            self.assertEqual(rc, 0)
            self.assertEqual(kinds(calls), ["mkdir", "sync", "build"])
            receipt = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual((receipt["status"], receipt["mode"]),
                             ("pass", "clean-fresh"))
            self.assertEqual(receipt["clean_reserve"]["returncode"], 0)
            calls.clear()  # check-only reserves nothing; incremental neither
            with mock.patch.object(mod, "REPO", repo), \
                    mock.patch.object(mod, "run_cmd", fake_run(calls)):
                self.assertEqual(mod.execute(mod.parse_args(
                    ["--clean", "--check-only"])), 0)
                self.assertEqual(mod.execute(mod.parse_args(
                    ["--out", str(Path(tmp) / "incr.json")])), 0)
            self.assertEqual(kinds(calls), ["sync", "build"])


class TestNegative(unittest.TestCase):
    def test_minus_existing_dir_refused_before_sync(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = full_tree(Path(tmp) / "repo"); calls: list = []
            out = Path(tmp) / "fail.json"
            with mock.patch.object(mod, "REPO", repo), \
                    mock.patch.object(mod, "run_cmd", fake_run(calls, mkdir_rc=1)):
                rc = mod.execute(mod.parse_args(["--clean", "--out", str(out)]))
            self.assertEqual(rc, 1)
            self.assertEqual(kinds(calls), ["mkdir"])  # no sync/build sent
            receipt = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(receipt["status"], "fail")
            self.assertIn("reservation failed", receipt["error"])

    def test_minus_missing_flake_and_driver_refused_locally(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = full_tree(Path(tmp) / "repo")
            (repo / "flake.lock").unlink()
            self.assertEqual(mod.find_missing_fresh_paths(repo), ["flake.lock"])
            (repo / "flake.lock").write_text("lock\n")
            (repo / "flake.nix").unlink(); (repo / "flake.nix").mkdir()
            self.assertEqual(mod.find_missing_fresh_paths(repo), ["flake.nix"])
            (repo / "flake.nix").rmdir(); (repo / "flake.nix").write_text("{}\n")
            (repo / DRIVER_HS).unlink()
            self.assertEqual(mod.find_missing_fresh_paths(repo), [DRIVER_HS])
            calls: list = []
            with mock.patch.object(mod, "REPO", repo), \
                    mock.patch.object(mod, "run_cmd", fake_run(calls)):
                rc = mod.execute(mod.parse_args(
                    ["--clean", "--out", str(Path(tmp) / "f.json")]))
            self.assertEqual((rc, calls), (1, []))

    def test_minus_unbounded_remote_dirs_refused(self) -> None:
        bad = ["/build/../etc/x", "/build/..", "/build/.", "/tmp/clean79",
               "/build/x;id", "/build/$(id)", "/build/a b", "/build//x",
               "/build/x/", "/build", "relative/x", "/build/x\nid"]
        for candidate in bad:
            with self.assertRaises(mod.OffloadError, msg=candidate):
                mod.check_clean_remote_dir(candidate)
        ok = "/build/jvm-ghc-linux9-clean-fresh79"
        self.assertEqual(mod.check_clean_remote_dir(ok), ok)
        with tempfile.TemporaryDirectory() as tmp:
            repo = full_tree(Path(tmp) / "repo"); calls: list = []
            with mock.patch.object(mod, "REPO", repo), \
                    mock.patch.object(mod, "run_cmd", fake_run(calls)):
                rc = mod.execute(mod.parse_args(
                    ["--clean", "--remote-dir", "/build/../etc/x",
                     "--out", str(Path(tmp) / "f.json")]))
            self.assertEqual((rc, calls), (1, []))
if __name__ == "__main__":
    unittest.main()
