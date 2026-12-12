#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 triad: epoch covers live unified roots; bootstrap never signals
any process (nothing writes pid records; spawners own lifecycle via socket).
Hermetic stubs; only real process is the test's `sleep`, must survive. No remote."""
from __future__ import annotations

import os, subprocess, sys, tempfile, unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
BOOT = REPO / "scripts/pixel_remote_bootstrap.sh"
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))
from scripts import remote_preflight as rp  # noqa: E402

ROOTS = ["mstg", "jstg", "codegen", "clr", "llvm", "wasmgc", "declscc",
         "driver", "ghcd"]


def exe(p: Path, body: str) -> None:
    p.write_text(body, encoding="utf-8")
    p.chmod(0o755)

class Base(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="g37-epoch-"))
        self.addCleanup(lambda: subprocess.run(
            ["rm", "-rf", str(self.tmp)], capture_output=True))
        self.repo = self.tmp / "repo"; self.repo.mkdir()
        env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull,
                   GIT_CONFIG_SYSTEM=os.devnull)
        for cmd in (["git", "init", "-q", "-b", "master", str(self.repo)],
                    ["git", "-C", str(self.repo), "-c", "user.name=t", "-c",
                     "user.email=t@t", "commit", "-q", "--allow-empty", "-m", "i"]):
            subprocess.run(cmd, check=True, env=env, capture_output=True, timeout=60)
        for r in ROOTS:
            d = self.repo / "native-hs" / r; d.mkdir(parents=True)
            (d / "M.hs").write_text("module M where\nv=1\n")
        self.src = self.tmp / "ghc-src"; self.src.mkdir()
        (self.src / "VERSION").write_text("9.14.1\n")
        self.bin = self.tmp / "bin"; self.bin.mkdir()
        self.ev = self.tmp / "events.log"
        exe(self.bin / "ghc-pkg", "#!/bin/sh\necho 'version 9.14.1'\n")
        exe(self.bin / "pkill", f"#!/bin/sh\necho \"pkill $*\" >> {self.ev}\n")
        exe(self.bin / "pgrep", f"#!/bin/sh\n[ -f {self.tmp}/pgrep-hit ] && cat {self.tmp}/pgrep-hit; [ -f {self.tmp}/pgrep-hit ]\n")
        self.make = self.tmp / "make"
        exe(self.make, f"#!/bin/sh\necho \"make $*\" >> {self.ev}\n")
        self.prefix = self.tmp / "prefix"; self.prefix.mkdir()
        self.sleeper = subprocess.Popen(["sleep", "30"])
        self.addCleanup(lambda: (self.sleeper.terminate(), self.sleeper.wait()))
    def env(self) -> dict:
        e = dict(os.environ)
        e.update(PATH=f"{self.bin}:{e.get('PATH','')}", GHC_SRC=str(self.src), MAKE=str(self.make), MAKE_BIN=str(self.make), TIMEOUT_BIN=str(self.make), IN_NIX_SHELL="1", GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_SYSTEM=os.devnull)
        for k in ("PIXEL_BOOTSTRAP_NO_STALE_KILL", "GHC_PKG", "PYTHONPATH"):
            e.pop(k, None)
        return e
    def run_boot(self, *a: str) -> subprocess.CompletedProcess:
        argv = ["bash", str(BOOT), "--variant", "temurin-jar", "--way", "normal", "--prefix", str(self.prefix), "--install-prefix", str(self.tmp / "inst"), "--out-dir", str(self.tmp / "out"), *a]
        return subprocess.run(argv, cwd=self.repo, env=self.env(), capture_output=True, text=True, timeout=120)
    def dry_epoch(self) -> str:
        p = self.run_boot("--dry-run")
        self.assertEqual(p.returncode, 0, p.stderr)
        for line in p.stdout.splitlines():
            if line.startswith("BOOT_EPOCH="):
                return line.split("=", 1)[1].strip()
        self.fail(f"no BOOT_EPOCH in stdout:\n{p.stdout}")
    def events(self) -> str:
        return self.ev.read_text() if self.ev.is_file() else ""
    def owned_pidfile(self) -> Path:
        pf = self.prefix / ".ghcd.pid"
        pf.write_text(f"{self.sleeper.pid}\n")
        return pf
    def assertNoSignal(self) -> None:
        # No kill stub exists any more: a real signal would kill sleeper.
        self.assertNotIn("pkill", self.events())
        self.assertIsNone(self.sleeper.poll())


class RegressionTest(Base):
    def test_regression_dry_run_never_signals_owned(self) -> None:
        # Pre-fix: entry sweep ran pkill even under --dry-run.
        self.owned_pidfile()
        p = self.run_boot("--dry-run")
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertIn("dry-run: owned-daemon shutdown skipped", p.stderr)
        self.assertNoSignal()

    def test_regression_mstg_change_moves_epoch(self) -> None:
        base = self.dry_epoch()
        f = self.repo / "native-hs/mstg/M.hs"
        f.write_text("module M where\nv=2\n")
        self.assertNotEqual(base, self.dry_epoch())


class PositiveTest(Base):
    def test_positive_dead_pid_record_cleared_run_proceeds(self) -> None:
        gone = subprocess.Popen(["sleep", "30"])
        dead_pid = gone.pid
        gone.terminate(); gone.wait()
        pf = self.prefix / ".ghcd.pid"
        pf.write_text(f"{dead_pid}\n")
        p = self.run_boot()
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertIn("not running", p.stderr)
        self.assertFalse(pf.exists())
        self.assertNoSignal()

    def test_positive_each_live_root_moves_epoch(self) -> None:
        for r in ROOTS:
            with self.subTest(root=r):
                f = self.repo / f"native-hs/{r}/M.hs"
                orig = f.read_text(); base = self.dry_epoch()
                f.write_text(orig + "--x\n")
                self.assertNotEqual(base, self.dry_epoch())
                f.write_text(orig)
        for r in ROOTS:  # preflight mirror
            self.assertTrue(rp.needs_epoch_invalidation([f"native-hs/{r}/X.hs"]), r)
        self.assertFalse(rp.needs_epoch_invalidation(["native-hs/mstgfoo/X.hs"]))


class NegativeTest(Base):
    def test_negative_live_recorded_pid_refused_never_signalled(self) -> None:
        # Regression: pre-fix code SIGTERMed a live pid whose cmdline
        # merely contained "ghcd" -- a recycled pid or an editor would
        # die. Bootstrap cannot verify record ownership, so it refuses.
        self.owned_pidfile()
        p = self.run_boot()
        self.assertNotEqual(p.returncode, 0)
        self.assertIn("refusing to signal", p.stderr)
        self.assertNoSignal()

    def test_negative_unowned_stale_daemon_fails_closed(self) -> None:
        (self.tmp / "pgrep-hit").write_text("424242\n")
        p = self.run_boot()
        self.assertNotEqual(p.returncode, 0)
        self.assertIn("not owned by this PREFIX", p.stderr)
        self.assertNoSignal()

    def test_negative_malformed_pidfile_fails_closed(self) -> None:
        (self.prefix / ".ghcd.pid").write_text("not-a-pid\n")
        p = self.run_boot()
        self.assertNotEqual(p.returncode, 0)
        self.assertIn("malformed pid", p.stderr)
        self.assertNoSignal()


if __name__ == "__main__":
    unittest.main()
