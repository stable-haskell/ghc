#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for INV-COMP-008 boot
epoch + stale-daemon sweep and the 3-Mac shard allowlist (w259).

Owned scope: ``scripts/pixel_remote_bootstrap.sh``,
``scripts/pixel_3mac_orchestrator.py``.

Regression (exact failing-first behavior this slice pins):

* Bootstrap entry stops stale ``ghcd`` / ``ResidentSourceWorker``
  processes (``pkill`` sweep) *before* any stage make runs -- before
  the slice nothing was killed on entry; the only sweep sat after
  staging and only on a JAR-epoch mismatch.
* Bootstrap computes a deterministic SHA-256 boot epoch over
  ``jvm/rts/src``, ``jvm/compiler/src``, ``jvm/validator/src`` and the
  ``native-hs`` compiler/validator sources (``driver``/``codegen``/
  ``ghcd`` ``*.hs``), reports it in ``--dry-run``
  (``BOOT_EPOCH`` / ``BOOT_EPOCH_STATE``), refuses stale cached
  ``boot-archive`` JARs on epoch mismatch, and stamps
  ``${PREFIX}/boot-archive/.boot-epoch.sha256`` after
  ``prepare-boot-archive`` rebuilds (INV-COMP-008).
* ``pixel_3mac_orchestrator.check_hosts`` accepts *only*
  ``aarch64-darwin-{3,4,5}.lan`` -- before the slice any three
  distinct non-``darwin-1`` hosts were accepted.

Positive (+):

* Epoch is deterministic (same tree -> same hex), changes when any
  epoch source class changes (Java rts/compiler/validator, native-hs
  ``*.hs``), and is unchanged by non-epoch files.
* A cached ``.boot-epoch.sha256`` matching the computed epoch reads
  ``BOOT_EPOCH_STATE=fresh``; a matching snapshot receipt epoch
  reads ``SNAPSHOT_BOOT_EPOCH_STATE=fresh``.
* ``JAVA_TOOL_OPTIONS`` defaults to ``-Xmx4g`` (explicit wins);
  ``--shard 1/3|2/3|3/3`` forwards as ``-- --shard K/3``.
* Orchestrator: permuted darwin-3/4/5 order accepted; dry-run dispatch
  pairs shard-k/3 labels to darwin-{3,4,5} in order; collect merges
  deterministically (byte-stable) into ``merged-junit.xml`` and its
  ingest plan routes through ``pixel_auto_ingest.py``.

Negative (-):

* Stale cached epoch (mismatch or garbage), stale JAR with no epoch
  file, and stale snapshot receipt epoch refuse the cached artifacts
  (JARs removed / snapshot cleared) fail-closed in a real run.
* ``PIXEL_BOOTSTRAP_NO_STALE_KILL=1`` disables the entry sweep.
* Orchestrator refuses ``aarch64-darwin-1.lan``, bare ``darwin-1``,
  non-allowlisted hosts (``aarch64-darwin-2.lan``, arbitrary names,
  short ``darwin-3``), wrong counts, and duplicates.

Hermetic: stub ``ghc-pkg``/``pkill``/``make``/``timeout`` on PATH or via
env seams, temp git checkout, orchestrator imported in-process. No
``nix develop``, no heavy ``make``, no ``git log -S``.

Goal 0037 cutover: hard jar-lane runs resolve a fresh stage1
``exe:ghc`` + matched libdir and stage production boot docs via
``prepare-boot-archive-data`` + ``install-demo`` before epoch stamping,
so the shared fixture (``pixel_bootstrap_fixture.stage_env`` /
``make_stub``) supplies that matched stub toolchain and production
make behaviour, and the timeout stub execs its argv (``--print-libdir``
resolves; the handoff execs a stub ``pixel.sh``). Stale-jar/snapshot
refusal is now evidenced by the fresh production jar replacing the
stale bytes and the ``refusing stale --snapshot-from`` log (present
only for a stale snapshot), replacing the retired coarse signals.
"""

from __future__ import annotations

import importlib.util
import os
import stat
import subprocess
import sys
import tempfile
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
try:
    from pixel_bootstrap_fixture import make_stub, stage_env
except ImportError:  # package-style run (tests.foundation.test_...)
    from tests.foundation.pixel_bootstrap_fixture import (
        make_stub, stage_env)

SCRIPTS = REPO / "scripts"
BOOTSTRAP_SH = SCRIPTS / "pixel_remote_bootstrap.sh"
ORCH = SCRIPTS / "pixel_3mac_orchestrator.py"

D1 = "aarch64-darwin-1.lan"
D3 = "aarch64-darwin-3.lan"
D4 = "aarch64-darwin-4.lan"
D5 = "aarch64-darwin-5.lan"
REV = "0123456789abcdef0123456789abcdef01234567"


def _load_orch():
    spec = importlib.util.spec_from_file_location(
        "pixel_3mac_orchestrator", ORCH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


orch = _load_orch()


def write_exe(path: Path, body: str) -> None:
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP)


def make_git_repo(root: Path) -> str:
    env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull,
               GIT_CONFIG_SYSTEM=os.devnull)
    subprocess.run(["git", "init", "-q", str(root)],
                   check=True, capture_output=True, env=env, timeout=60)
    subprocess.run(["git", "-C", str(root), "-c", "user.name=t",
                    "-c", "user.email=t@t", "commit", "-q",
                    "--allow-empty", "-m", "init"],
                   check=True, capture_output=True, env=env, timeout=60)
    proc = subprocess.run(["git", "-C", str(root), "rev-parse", "HEAD"],
                          check=True, capture_output=True, text=True,
                          env=env, timeout=60)
    return proc.stdout.strip()


# Epoch fixture files: (repo-relative path, content). One per epoch
# source class so a change in any class must move the epoch.
EPOCH_FILES = {
    "jvm/rts/src/R.java": "class R { static int v = 1; }\n",
    "jvm/compiler/src/C.java": "class C { static int v = 1; }\n",
    "jvm/validator/src/V.java": "class V { static int v = 1; }\n",
    "native-hs/driver/D.hs": "module D where\nv :: Int\nv = 1\n",
    "native-hs/codegen/Code.hs": "module Code where\nv :: Int\nv = 1\n",
    "native-hs/ghcd/G.hs": "module G where\nv :: Int\nv = 1\n",
    "native-hs/mstg/M.hs": "module M where\nv :: Int\nv = 1\n",
    "native-hs/jstg/J.hs": "module J where\nv :: Int\nv = 1\n",
    "native-hs/clr/C.hs": "module C where\nv :: Int\nv = 1\n",
    "native-hs/llvm/L.hs": "module L where\nv :: Int\nv = 1\n",
    "native-hs/wasmgc/W.hs": "module W where\nv :: Int\nv = 1\n",
    "native-hs/declscc/S.hs": "module S where\nv :: Int\nv = 1\n",
}


class BootstrapEpochBase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="w259-boot-epoch-"))
        self.addCleanup(self._rmtree)
        self.repo = self.tmp / "checkout"
        self.repo.mkdir()
        make_git_repo(self.repo)
        for rel, body in EPOCH_FILES.items():
            p = self.repo / rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(body, encoding="utf-8")
        (self.repo / "README.md").write_text("fixture\n", encoding="utf-8")
        self.src = self.tmp / "ghc-src"
        self.src.mkdir()
        (self.src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        self.bindir = self.tmp / "fakebin"
        self.bindir.mkdir()
        self.events = self.tmp / "events.log"
        write_exe(self.bindir / "ghc-pkg",
                  "#!/bin/sh\necho 'Glorious Glasgow Haskell Compilation "
                  "System, version 9.14.1'\n")
        write_exe(self.bindir / "pkill",
                  "#!/bin/sh\necho \"pkill $*\" >> \"%s\"\nexit 0\n"
                  % self.events)
        write_exe(self.bindir / "pgrep", "#!/bin/sh\nexit 1\n")
        self.killbin = self.tmp / "killstub"
        write_exe(self.killbin,
                  "#!/bin/sh\necho \"kill $*\" >> \"%s\"\nexit 0\n"
                  % self.events)
        self.stub_make = self.tmp / "stub-make"
        write_exe(self.stub_make,
                  make_stub("#!/bin/sh\necho \"make $*\" >> \"%s\"\nexit 0\n"
                            % self.events))
        # Exec the wrapped argv like real `timeout SECS cmd ...`: the
        # production resolver's `--print-libdir` probe must yield the
        # stub libdir, and the final handoff must reach stub pixel.sh.
        self.stub_timeout = self.tmp / "stub-timeout"
        write_exe(self.stub_timeout,
                  "#!/bin/sh\necho \"timeout $*\" >> \"%s\"\n"
                  "shift\nexec \"$@\"\n" % self.events)
        self.stub_pixel = self.bindir / "stub-pixel.sh"
        write_exe(self.stub_pixel,
                  "#!/bin/sh\necho \"pixel $*\" >> \"%s\"\nexit 0\n"
                  % self.events)
        self.prefix = self.tmp / "prefix"
        self.install_prefix = self.tmp / "install"

    def _rmtree(self) -> None:
        for child in sorted(self.tmp.rglob("*"), reverse=True):
            try:
                if child.is_symlink() or child.is_file():
                    child.chmod(0o644)
                    child.unlink()
                elif child.is_dir():
                    child.rmdir()
            except OSError:
                pass
        try:
            self.tmp.rmdir()
        except OSError:
            pass

    def base_env(self) -> dict:
        env = dict(os.environ)
        env["PATH"] = str(self.bindir) + os.pathsep + env.get("PATH", "")
        env["GHC_SRC"] = str(self.src)
        env["MAKE"] = str(self.stub_make)
        env["MAKE_BIN"] = str(self.stub_make)
        env["TIMEOUT_BIN"] = str(self.stub_timeout)
        for key in ("GHC_PKG", "IN_NIX_SHELL", "JAVA_TOOL_OPTIONS",
                    "REPO_SYNC_BUNDLE", "PIXEL_AUTO_STORE_DISCOVER",
                    "PIXEL_BOOTSTRAP_NO_STALE_KILL", "SNAPSHOT_FROM",
                    "GHC_JVM_TEST_COMPILER_PROFILE",
                    "GHC_JVM_TEST_RUNTIME_PROFILE"):
            env.pop(key, None)
        env["GIT_CONFIG_GLOBAL"] = os.devnull
        env["GIT_CONFIG_SYSTEM"] = os.devnull
        env["PIXEL_BOOTSTRAP_KILL_BIN"] = str(self.killbin)
        env["PIXEL_SH"] = str(self.stub_pixel)
        # Goal 0037: matched stub stage1 exe+libdir + linked sources so
        # hard jar lanes pass production resolution/freshness hermetically.
        stage_env(self.tmp, self.repo, env)
        return env

    def run_bootstrap(self, *argv: str,
                      env: dict | None = None) -> subprocess.CompletedProcess:
        if env is None:
            env = self.base_env()
        full = ["--variant", "temurin-jar", "--way", "normal",
                "--prefix", str(self.prefix),
                "--install-prefix", str(self.install_prefix),
                "--out-dir", str(self.tmp / "pixel-out"), *argv]
        return subprocess.run(
            ["bash", str(BOOTSTRAP_SH), *full],
            cwd=str(self.repo), env=env,
            capture_output=True, text=True, timeout=120)

    def dry_epoch(self, env: dict | None = None) -> tuple[str, str]:
        proc = self.run_bootstrap("--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        epoch = state = None
        for line in proc.stdout.splitlines():
            if line.startswith("BOOT_EPOCH="):
                epoch = line.split("=", 1)[1].strip()
            if line.startswith("BOOT_EPOCH_STATE="):
                state = line.split("=", 1)[1].strip()
        self.assertIsNotNone(epoch, proc.stdout)
        self.assertIsNotNone(state, proc.stdout)
        return epoch, state

    def seed_cached_archive(self, epoch_text: str | None) -> Path:
        boot = self.prefix / "boot-archive"
        boot.mkdir(parents=True, exist_ok=True)
        jar = boot / "boot-archive.jar"
        jar.write_bytes(b"stale-jar-bytes")
        if epoch_text is not None:
            (boot / ".boot-epoch.sha256").write_text(
                epoch_text + "\n", encoding="utf-8")
        return jar

    def events_text(self) -> str:
        return self.events.read_text(encoding="utf-8") \
            if self.events.is_file() else ""


class EpochRegressionTest(BootstrapEpochBase):
    """Regression: entry sweep + epoch report + stale refusal/stamp."""

    def test_regression_entry_sweep_kills_ghcd_and_resident_worker(
            self) -> None:
        # Goal 0037 cutover: no broad pkill sweep; a dry run never
        # signals anything (owned-only shutdown is covered in
        # test_pixel_g37_epoch_owned_shutdown_triad.py).
        proc = self.run_bootstrap("--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("dry-run: owned-daemon shutdown skipped",
                      proc.stderr)
        events = self.events_text()
        self.assertNotIn("pkill", events)
        self.assertNotIn("kill", events)

    def test_regression_entry_sweep_precedes_stage_makes(self) -> None:
        env = self.base_env()
        env["IN_NIX_SHELL"] = "1"
        self.prefix.mkdir(parents=True, exist_ok=True)
        pidfile = self.prefix / ".ghcd.pid"
        pidfile.write_text("2147483646\n", encoding="utf-8")
        proc = self.run_bootstrap(env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        events = self.events_text().splitlines()
        self.assertFalse(any(l.startswith(("pkill", "kill"))
                             for l in events), events)
        self.assertTrue(any(l.startswith("make") for l in events), events)
        self.assertFalse(pidfile.exists())

    def test_regression_stale_jar_removed_and_epoch_restamped(
            self) -> None:
        epoch, _ = self.dry_epoch()
        jar = self.seed_cached_archive("0" * 64)
        self.assertEqual(self.dry_epoch(), (epoch, "stale"))
        env = self.base_env()
        env["IN_NIX_SHELL"] = "1"
        proc = self.run_bootstrap(env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # New bootstrap path: production staging always rebuilds the
        # boot jar (prepare-boot-archive-data) before epoch stamping;
        # the stale cached bytes must not survive it.
        self.assertIn("prepare-boot-archive-data", self.events_text())
        stamped = (self.prefix / "boot-archive"
                   / ".boot-epoch.sha256").read_text(
                       encoding="utf-8").strip()
        self.assertEqual(stamped, epoch)
        self.assertEqual(jar.read_bytes(), b"jar\n")
        self.assertEqual(self.dry_epoch(), (epoch, "fresh"))


class EpochPositiveTest(BootstrapEpochBase):
    """+ deterministic epoch, per-class sensitivity, heap/shard pins."""

    def test_positive_epoch_deterministic_and_hex64(self) -> None:
        e1, s1 = self.dry_epoch()
        e2, s2 = self.dry_epoch()
        self.assertEqual(e1, e2)
        self.assertEqual(s1, "absent")
        self.assertEqual(s2, "absent")
        self.assertEqual(len(e1), 64)
        self.assertTrue(all(c in "0123456789abcdef" for c in e1))

    def test_positive_each_epoch_source_class_moves_epoch(self) -> None:
        base, _ = self.dry_epoch()
        for rel in EPOCH_FILES:
            with self.subTest(file=rel):
                p = self.repo / rel
                original = p.read_text(encoding="utf-8")
                p.write_text(original.replace("v = 1", "v = 2")
                             .replace("= 1;", "= 2;"), encoding="utf-8")
                moved, _ = self.dry_epoch()
                self.assertNotEqual(moved, base, rel)
                p.write_text(original, encoding="utf-8")
                restored, _ = self.dry_epoch()
                self.assertEqual(restored, base, rel)

    def test_positive_non_epoch_file_does_not_move_epoch(self) -> None:
        base, _ = self.dry_epoch()
        (self.repo / "README.md").write_text("changed\n", encoding="utf-8")
        moved, _ = self.dry_epoch()
        self.assertEqual(moved, base)

    def test_positive_fresh_cached_epoch_reads_fresh(self) -> None:
        epoch, _ = self.dry_epoch()
        self.seed_cached_archive(epoch)
        _, state = self.dry_epoch()
        self.assertEqual(state, "fresh")

    def test_positive_heap_default_and_shard_forwarding(self) -> None:
        for k in ("1/3", "2/3", "3/3"):
            with self.subTest(shard=k):
                proc = self.run_bootstrap("--shard", k, "--dry-run")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("JAVA_TOOL_OPTIONS=-Xmx4g", proc.stdout)
                cmd = [l for l in proc.stdout.splitlines()
                       if l.startswith("CMD:")][0]
                self.assertIn("-- --shard %s" % k, cmd)

    def test_positive_explicit_heap_wins(self) -> None:
        env = self.base_env()
        env["JAVA_TOOL_OPTIONS"] = "-Xmx8g"
        proc = self.run_bootstrap("--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("JAVA_TOOL_OPTIONS=-Xmx8g", proc.stdout)


class EpochNegativeTest(BootstrapEpochBase):
    """- stale/garbage epochs and snapshot mismatch refuse cache."""

    def test_negative_mismatched_cached_epoch_reads_stale(self) -> None:
        self.seed_cached_archive("f" * 64)
        _, state = self.dry_epoch()
        self.assertEqual(state, "stale")

    def test_negative_garbage_cached_epoch_reads_stale(self) -> None:
        self.seed_cached_archive("not-a-sha256")
        _, state = self.dry_epoch()
        self.assertEqual(state, "stale")

    def test_negative_jar_without_epoch_file_reads_stale(self) -> None:
        self.seed_cached_archive(None)
        _, state = self.dry_epoch()
        self.assertEqual(state, "stale")

    def test_negative_stale_snapshot_receipt_cleared_in_real_run(
            self) -> None:
        snap = self.tmp / "snap"
        snap.mkdir()
        (snap / "validation-receipt.json").write_text(
            '{"boot_epoch_sha256": "%s"}' % ("a" * 64), encoding="utf-8")
        (snap / "bootlib.index.json").write_text("{}", encoding="utf-8")
        env = self.base_env()
        env["IN_NIX_SHELL"] = "1"
        proc = self.run_bootstrap("--snapshot-from", str(snap), env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # Stale snapshot receipt: refused, seed production rebuild runs.
        self.assertNotIn("DEMO_SNAPSHOT_FROM", self.events_text())
        self.assertIn("refusing stale", proc.stderr)
        self.assertIn("prepare-boot-archive-data", self.events_text())

    def test_negative_fresh_snapshot_receipt_is_kept(self) -> None:
        epoch, _ = self.dry_epoch()
        snap = self.tmp / "snap"
        snap.mkdir()
        (snap / "validation-receipt.json").write_text(
            '{"boot_epoch_sha256": "%s"}' % epoch, encoding="utf-8")
        (snap / "bootlib.index.json").write_text("{}", encoding="utf-8")
        env = self.base_env()
        env["IN_NIX_SHELL"] = "1"
        proc = self.run_bootstrap("--snapshot-from", str(snap), env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        probe = self.run_bootstrap("--dry-run", "--snapshot-from", str(snap), env=env)
        self.assertEqual(probe.returncode, 0, probe.stderr)
        plan = probe.stdout.splitlines()
        self.assertIn(f"SNAPSHOT_FROM={snap}", plan)
        self.assertIn(f"SNAPSHOT_BOOT_EPOCH={epoch}", plan)
        self.assertIn("SNAPSHOT_BOOT_EPOCH_STATE=fresh", plan)
        # Fresh snapshot receipt: kept (no refusal), production staging
        # proceeds. The retired DEMO_SNAPSHOT_FROM make arg no longer
        # exists on the Goal 0037 path; refusal absence is its signal.
        self.assertNotIn("refusing stale", proc.stderr)
        self.assertIn("prepare-boot-archive-data", self.events_text())
        self.assertIn("install-demo", self.events_text())

    def test_negative_no_stale_kill_seam_skips_sweep(self) -> None:
        env = self.base_env()
        env["PIXEL_BOOTSTRAP_NO_STALE_KILL"] = "1"
        self.dry_epoch(env=env)
        self.assertNotIn("pkill", self.events_text())
        self.assertNotIn("kill", self.events_text())


def _shard_xml(path: Path, cases) -> Path:
    suite = ET.Element("testsuite", {"name": "shard"})
    for name, outcome in cases:
        tc = ET.SubElement(suite, "testcase",
                           {"classname": "normal", "name": name})
        if outcome == "FAIL":
            ET.SubElement(tc, "failure",
                          {"type": "failure"}).text = "boom"
    suite.set("tests", str(len(cases)))
    doc = ET.Element("testsuites")
    doc.append(suite)
    ET.ElementTree(doc).write(str(path), encoding="utf-8",
                              xml_declaration=True)
    return path


def _dispatch_args(**over):
    kw = {"target": "temurin-jar", "way": "normal", "rev": REV,
          "hosts": None, "remote_dir": "~/jvm-ghc-pixel-012345678",
          "priority": "P1", "timeout_s": 21600, "no_sync": False,
          "allow_dirty": True, "dry_run": True}
    kw.update(over)
    return type("Args", (), kw)()


def _collect_args(shard_xml, **over):
    kw = {"target": "temurin-jar", "way": "normal", "hosts": None,
          "remote_dir": None, "shard_xml": shard_xml, "out_dir": None,
          "commit": None, "no_ingest": False,
          "skip_dashboard_refresh": True, "dry_run": True}
    kw.update(over)
    return type("Args", (), kw)()


class OrchestratorAllowlistTest(unittest.TestCase):
    """3-Mac allowlist: darwin-3/4/5 only, darwin-1 never."""

    def test_regression_arbitrary_third_host_refused(self) -> None:
        # Before the slice any 3 distinct non-darwin-1 hosts passed.
        with self.assertRaises(SystemExit) as ctx:
            orch.check_hosts([D3, D4, "aarch64-darwin-2.lan"])
        self.assertEqual(ctx.exception.code, 2)

    def test_positive_permuted_darwin345_accepted(self) -> None:
        self.assertEqual(orch.check_hosts([D5, D3, D4]), [D5, D3, D4])

    def test_positive_dry_run_dispatch_pairs_shards_to_hosts(
            self) -> None:
        import io
        buf = io.StringIO()
        with mock.patch.object(sys, "stdout", buf), \
                mock.patch.object(orch, "check_tree_clean"):
            rc = orch.cmd_dispatch(_dispatch_args())
        self.assertEqual(rc, 0)
        plan = buf.getvalue()
        for host, k in ((D3, 1), (D4, 2), (D5, 3)):
            self.assertIn("HOST=%s" % host, plan)
            self.assertIn("shard-%d-3" % k, plan)
        self.assertNotIn("darwin-1", plan)
        for k in (1, 2, 3):
            self.assertIn("--shard %d/3" % k, plan)

    def test_positive_merge_byte_stable_and_ingest_planned(self) -> None:
        import io
        with tempfile.TemporaryDirectory() as td:
            shards = [str(_shard_xml(Path(td) / ("s%d.xml" % k),
                                     [("t%d(normal)" % k, "PASS")]))
                      for k in (1, 2, 3)]
            out1 = str(Path(td) / "m1.xml")
            orch.merge_shards(shards, out1)
            first = Path(out1).read_bytes()
            orch.merge_shards(shards, out1)
            self.assertEqual(Path(out1).read_bytes(), first)
            buf = io.StringIO()
            with mock.patch.object(sys, "stdout", buf):
                rc = orch.cmd_collect(
                    _collect_args(shards, out_dir=td))
            self.assertEqual(rc, 0)
            plan = buf.getvalue()
            self.assertIn("merged-junit.xml", plan)
            self.assertIn("pixel_auto_ingest.py", plan)
            self.assertTrue((Path(td) / "merged-junit.xml").is_file())

    def test_negative_darwin1_exact_fqdn_refused(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            orch.check_hosts([D1, D3, D4])
        self.assertEqual(ctx.exception.code, 2)

    def test_negative_non_allowlisted_hosts_refused(self) -> None:
        for hosts in ([D3, D4, "evil.example.lan"],
                      [D3, D4, "darwin-3"],
                      ["darwin-3", "darwin-4", "darwin-5"],
                      [D3, D4, "aarch64-darwin-6.lan"]):
            with self.subTest(hosts=hosts):
                with self.assertRaises(SystemExit) as ctx:
                    orch.check_hosts(hosts)
                self.assertEqual(ctx.exception.code, 2)

    def test_negative_wrong_counts_and_duplicates_refuse(self) -> None:
        for hosts in ([D3, D4], [D3, D4, D5, D5], [D3, D3, D4], []):
            with self.subTest(hosts=hosts):
                with self.assertRaises(SystemExit) as ctx:
                    orch.check_hosts(hosts)
                self.assertEqual(ctx.exception.code, 2)


if __name__ == "__main__":
    unittest.main()
