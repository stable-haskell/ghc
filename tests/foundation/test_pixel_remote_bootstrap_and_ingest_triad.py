#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slice A2 triad: idempotent remote pixel bootstrap + junit auto-ingest.

Owned scope: ``scripts/pixel_remote_bootstrap.sh``,
``scripts/pixel_auto_ingest.py``.

* regression: the exact pre-slice failure modes, pinned so they can never
  silently return --
  (1) a ``*-raw-src`` tarball checkout was accepted as ``GHC_SRC`` and
  staging blew up minutes later instead of failing at preflight;
  (2) an empty (zero-testcase) ``junit.xml`` ingested as a vacuous
  all-pass run;
  (3) a stale host ``PYTHONPATH`` leaked into ``nix develop`` and the
  remote run died with ``No module named 'rpds.rpds'``;
  (4) a missing local ``git user.name``/``user.email`` made upstream
  ``runtests.py`` ``git notes`` spam ``Author identity unknown``.
* positive (+): valid variants/ways stage an exact dry-run handoff
  (``PYTHON``/``GHC_PKG``/``GHC_SRC``/``DAEMON_MODE``/``TIMEOUT_S``/``CMD``),
  daemon defaults ON, valid JUnit tallies ``PASS``/``FAIL``/
  ``UNEXPECTED_PASS`` exactly, local ingest emits compact JSON plus
  exactly 3 human lines, and deltas measure against the previous store.
* negative (-): unknown variants/ways, bad timeouts, a 9.8.4 ``ghc-pkg``,
  a missing toolchain, corrupt/empty/misrooted XML, failed rsync/ingest
  subprocesses, and a git-less directory all fail closed deterministically.

Zero live SSH: remote pulls go through a mocked ``subprocess.run`` that
asserts the ``remote_ssh --rsync`` argv shape; the bootstrap script runs
for real against stub ``ghc-pkg``/``make``/``nix`` shims on ``PATH``.

Speed S1 (``BootstrapHostAgnosticTest``): the same script submits from any
``--host mac-pool`` darwin-3/4/5 host with zero hardcoded ``d3``/``d4``/``d5``
paths -- clean-checkout probing, snapshot auto-detect, frontend auto-link.
"""

from __future__ import annotations

import io
import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(SCRIPTS))

import pixel_auto_ingest as ingest


def _load_pixel_bootstrap_fixture():
    """Load the sibling fixture by path: works under module and file runs.

    Deliberately avoids ``sys.path`` mutation; fails closed when the
    fixture module is absent instead of silently staging nothing.
    """
    import importlib.util

    fixture_path = Path(__file__).resolve().with_name(
        "pixel_bootstrap_fixture.py")
    spec = importlib.util.spec_from_file_location(
        "pixel_bootstrap_fixture", fixture_path)
    if spec is None or spec.loader is None:
        raise ImportError(
            "pixel_bootstrap_fixture.py missing beside %s" % fixture_path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


_PIXEL_FIXTURE = _load_pixel_bootstrap_fixture()
stage_env = _PIXEL_FIXTURE.stage_env
make_stub = _PIXEL_FIXTURE.make_stub

BOOTSTRAP_SH = SCRIPTS / "pixel_remote_bootstrap.sh"

SAMPLE_JUNIT = """<?xml version="1.0" encoding="UTF-8"?>
<testsuite name="ghc-tests" tests="7">
  <testcase classname="normal" name="t1(normal)" time="0.1"/>
  <testcase classname="normal" name="t2(normal)" time="0.2"><failure type="unexpected failure" message="x">boom</failure></testcase>
  <testcase classname="normal" name="t3(normal)" time="0.1"><failure type="Unexpected pass" message="x">yay</failure></testcase>
  <testcase classname="normal" name="t4(normal)" time="0.0"><skipped/></testcase>
  <testcase classname="normal" name="t5(normal)" time="0.1"><failure type="expected failure" message="x">known</failure></testcase>
  <testcase classname="normal" name="t6(normal)" time="0.4"><error type="compile error" message="x">bad</error></testcase>
  <testcase classname="normal" name="t7(normal)" time="0.3"/>
</testsuite>
"""


def write_exe(path: Path, body: str) -> None:
    if path.name in ("make", "gmake"):
        body = make_stub(body)
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP)


def make_git_repo(root: Path) -> str:
    env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull,
               GIT_CONFIG_SYSTEM=os.devnull)
    subprocess.run(["git", "init", "-q", "-b", "master", str(root)],
                   check=True, capture_output=True, env=env, timeout=60)
    # The bundle reset runs git clean. A real source checkout tracks
    # the files used for the compiler freshness check.
    stage_env(root.parent, root, {})
    subprocess.run(["git", "-C", str(root), "add", "native-hs", "frontend"],
                   check=True, capture_output=True, env=env, timeout=60)
    subprocess.run(["git", "-C", str(root), "-c", "user.name=t",
                    "-c", "user.email=t@t", "commit", "-q", "--allow-empty",
                    "-m", "init"], check=True, capture_output=True,
                   env=env, timeout=60)
    proc = subprocess.run(["git", "-C", str(root), "rev-parse", "HEAD"],
                          check=True, capture_output=True, text=True,
                          env=env, timeout=60)
    return proc.stdout.strip()


def make_ghc_src(root: Path) -> Path:
    src = root / "ghc-src"
    src.mkdir()
    (src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
    return src


def make_store_src(path: Path) -> Path:
    """Full extracted-tree store fixture: VERSION plus testsuite driver.

    Store auto-discovery (job-1653) only accepts candidates carrying
    ``testsuite/driver/runtests.py``; fixtures on that path must use this
    helper, never a bare VERSION-only dir (the exact d3 partial-checkout
    shape the gate refuses).
    """
    path.mkdir(parents=True, exist_ok=True)
    (path / "VERSION").write_text("9.14.1\n", encoding="utf-8")
    driver = path / "testsuite" / "driver"
    driver.mkdir(parents=True, exist_ok=True)
    (driver / "runtests.py").write_text(
        "# stub testsuite driver\n", encoding="utf-8")
    return path


def make_fake_bin(root: Path, version: str) -> Path:
    bindir = root / "fakebin"
    bindir.mkdir()
    write_exe(bindir / "ghc-pkg",
              "#!/bin/sh\necho 'Glorious Glasgow Haskell Compilation "
              "System, version %s'\n" % version)
    return bindir


class BootstrapBase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="a2-bootstrap-"))
        self.addCleanup(lambda: self._rmtree(self.tmp))
        self.repo = self.tmp / "checkout"
        self.repo.mkdir()
        self.head = make_git_repo(self.repo)
        self.src = make_ghc_src(self.tmp)
        self.bindir = make_fake_bin(self.tmp, "9.14.1")

    @staticmethod
    def _rmtree(path: Path) -> None:
        for child in sorted(path.rglob("*"), reverse=True):
            try:
                if child.is_symlink():
                    # Never chmod a symlink: it would rewrite the target
                    # (possibly a pinned store file) instead of the link.
                    child.unlink()
                elif child.is_file():
                    child.chmod(0o644)
                    child.unlink()
                elif child.is_dir():
                    child.rmdir()
            except OSError:
                pass
        try:
            path.rmdir()
        except OSError:
            pass

    def base_env(self) -> dict:
        env = dict(os.environ)
        env["PATH"] = str(self.bindir) + os.pathsep + env.get("PATH", "")
        env["GHC_SRC"] = str(self.src)
        env.pop("GHC_PKG", None)
        # Hermetic tests start OUTSIDE any Nix shell: a parent
        # `nix develop` exports IN_NIX_SHELL, which would make the script
        # skip PYTHONPATH sanitization and nix re-entry. Pop it unless a
        # test explicitly opts in by setting it after base_env().
        env.pop("IN_NIX_SHELL", None)
        env["GIT_CONFIG_GLOBAL"] = os.devnull
        env["GIT_CONFIG_SYSTEM"] = os.devnull
        stage_env(self.tmp, self.repo, env)
        return env

    def run_bootstrap(self, *argv: str, env: dict | None = None,
                      cwd: Path | None = None) -> subprocess.CompletedProcess:
        if env is None:
            env = self.base_env()
        return subprocess.run(
            ["bash", str(BOOTSTRAP_SH), *argv],
            cwd=str(cwd or self.repo), env=env,
            capture_output=True, text=True, timeout=120)

    def git_shim_dir(self, name: str) -> Path:
        """Working `git` for a restricted bare-SSH `PATH`.

        Inside `nix develop` on macOS, `PATH=/usr/bin:/bin` exposes only
        Apple `/usr/bin/git`, which dies via `xcrun`
        (`error: tool 'git' not found`). Symlink the working `git` into
        an isolated dir carrying nothing else (never a `ghc-pkg`) so
        `git rev-parse --git-dir` succeeds inside and outside Nix.
        """
        d = self.tmp / name
        d.mkdir(exist_ok=True)
        real_git = shutil.which("git")
        self.assertTrue(real_git, "need a working git for the shim")
        link = d / "git"
        if not link.exists():
            os.symlink(real_git, link)
        return d


class BootstrapPositiveTest(BootstrapBase):
    """+ valid inputs produce the exact dry-run handoff."""

    def test_dry_run_defaults_daemon_on(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("DAEMON_MODE=on", proc.stdout)
        self.assertIn("TIMEOUT_S=21600", proc.stdout)
        self.assertIn("GHC_SRC=%s" % self.src, proc.stdout)
        self.assertIn("GHC_PKG=", proc.stdout)
        self.assertIn("PYTHON=", proc.stdout)
        self.assertIn("CMD:", proc.stdout)
        # Goal 0037 jar-lane handoff facts (fixture stages a matched
        # exe/libdir pair): the dry-run report names the resolved
        # production toolchain and the production boot jar, never
        # <missing> placeholders.
        self.assertNotIn("EXE_GHC=<missing>", proc.stdout)
        self.assertNotIn("GHC_LIBDIR=<missing>", proc.stdout)
        self.assertIn("PRODUCTION_BOOT_JAR=", proc.stdout)
        self.assertIn("/boot-archive/boot-archive.jar", proc.stdout)

    def test_dry_run_no_daemon_off(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run",
                                  "--no-daemon")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("DAEMON_MODE=off", proc.stdout)

    def test_dry_run_custom_variant_way_outdir_timeout(self) -> None:
        proc = self.run_bootstrap("--variant", "graal-jar", "--way", "opt",
                                  "--out-dir", "pixel-out/custom",
                                  "--timeout-s", "3600", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("TIMEOUT_S=3600", proc.stdout)
        self.assertIn("graal-jar@", proc.stdout)
        self.assertIn("pixel-out/custom", proc.stdout)

    def test_dry_run_cmd_pins_exact_pixel_handoff(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--out-dir", "pixel-out/x", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        cmd = [line for line in proc.stdout.splitlines()
               if line.startswith("CMD:")]
        self.assertEqual(len(cmd), 1)
        self.assertIn("pixel.sh", cmd[0])
        self.assertIn("temurin-jar@%s" % self.head, cmd[0])
        self.assertIn("normal", cmd[0])
        self.assertIn("--out-dir pixel-out/x", cmd[0])

    def test_dry_run_is_idempotent(self) -> None:
        first = self.run_bootstrap("--variant", "temurin-jar",
                                   "--way", "normal", "--dry-run")
        second = self.run_bootstrap("--variant", "temurin-jar",
                                    "--way", "normal", "--dry-run")
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(second.returncode, 0, second.stderr)
        self.assertEqual(first.stdout, second.stdout)

    def test_stale_pythonpath_does_not_break_preflight(self) -> None:
        env = self.base_env()
        env["PYTHONPATH"] = "/nonexistent/stale-garbage"
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_git_identity_ensured_idempotently(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        env = self.base_env()
        name = subprocess.run(
            ["git", "-C", str(self.repo), "config", "user.name"],
            capture_output=True, text=True, env=env,
            timeout=60).stdout.strip()
        email = subprocess.run(
            ["git", "-C", str(self.repo), "config", "user.email"],
            capture_output=True, text=True, env=env,
            timeout=60).stdout.strip()
        self.assertTrue(name, "local git user.name must be configured")
        self.assertTrue(email, "local git user.email must be configured")
        again = self.run_bootstrap("--variant", "temurin-jar",
                                   "--way", "normal", "--dry-run")
        self.assertEqual(again.returncode, 0, again.stderr)
        self.assertEqual(proc.stdout, again.stdout)

    def test_in_nix_shell_preserves_pythonpath(self) -> None:
        env = self.base_env()
        env["IN_NIX_SHELL"] = "impure"
        env["PYTHONPATH"] = "/nix/store/fake-jsonschema/site-packages"
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn("unsetting stale PYTHONPATH", proc.stderr)


class BootstrapNegativeTest(BootstrapBase):
    """- invalid inputs fail closed with a clear diagnostic."""

    def assertBootstrapFails(self, *argv: str, match: str,
                             env: dict | None = None,
                             cwd: Path | None = None) -> str:
        proc = self.run_bootstrap(*argv, env=env, cwd=cwd)
        self.assertNotEqual(proc.returncode, 0,
                            "expected failure for %r" % (argv,))
        self.assertIn(match, proc.stderr)
        return proc.stderr

    def test_unknown_variant_refused(self) -> None:
        self.assertBootstrapFails("--variant", "wasmgc", "--way", "normal",
                                  "--dry-run", match="unknown variant")

    def test_unknown_way_refused(self) -> None:
        self.assertBootstrapFails("--variant", "temurin-jar",
                                  "--way", "bogus",
                                  "--dry-run", match="unknown way")

    def test_zero_timeout_refused(self) -> None:
        self.assertBootstrapFails("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--timeout-s", "0", "--dry-run",
                                  match="--timeout-s")

    def test_non_numeric_timeout_refused(self) -> None:
        self.assertBootstrapFails("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--timeout-s", "soon", "--dry-run",
                                  match="--timeout-s")

    def test_over_cap_timeout_refused(self) -> None:
        self.assertBootstrapFails("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--timeout-s", "21601", "--dry-run",
                                  match="6h cap")

    def test_ghc_pkg_984_refused(self) -> None:
        skew = self.tmp / "skewbin"
        skew.mkdir()
        write_exe(skew / "ghc-pkg",
                  "#!/bin/sh\necho 'Glorious Glasgow Haskell Compilation "
                  "System, version 9.8.4'\n")
        env = self.base_env()
        env["PATH"] = str(skew) + os.pathsep + env["PATH"]
        self.assertBootstrapFails("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--dry-run", match="9.8.4", env=env)

    def test_missing_ghc_pkg_refused(self) -> None:
        env = self.base_env()
        env["GHC_PKG"] = "/nonexistent/ghc-pkg"
        self.assertBootstrapFails("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--dry-run",
                                  match="missing or not executable",
                                  env=env)

    def test_raw_src_refused(self) -> None:
        raw = self.tmp / "ghc-9.14-raw-src"
        raw.mkdir()
        (raw / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        env = self.base_env()
        env["GHC_SRC"] = str(raw)
        self.assertBootstrapFails("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--dry-run", match="raw-src", env=env)

    def test_src_without_configure_or_version_refused(self) -> None:
        bare = self.tmp / "bare-src"
        bare.mkdir()
        env = self.base_env()
        env["GHC_SRC"] = str(bare)
        self.assertBootstrapFails("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--dry-run",
                                  match="configure.ac or VERSION",
                                  env=env)

    def test_missing_way_refused(self) -> None:
        self.assertBootstrapFails("--variant", "temurin-jar", "--dry-run",
                                  match="--way is required")

    def test_gitless_directory_refused(self) -> None:
        plain = self.tmp / "plain"
        plain.mkdir()
        self.assertBootstrapFails("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--dry-run", match="no .git", cwd=plain)


class BootstrapStagingTest(BootstrapBase):
    """+ non-dry-run jar staging: production boot capture, then the
    unified install; a prior nonempty install prefix refuses. The
    retired legacy receipt targets and the snapshot index are no
    longer consumed on the jar lane (production docs are built fresh).
    """

    def _stub_toolchain(self, prefix: Path) -> dict:
        env = self.base_env()
        stubbin = self.tmp / "stubbin"
        stubbin.mkdir(exist_ok=True)
        make_log = self.tmp / "make.log"
        write_exe(stubbin / "make",
                  "#!/bin/sh\necho \"$@\" >> '%s'\nexit 0\n" % make_log)
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        write_exe(stubbin / "timeout",
                  "#!/bin/sh\nshift\nexec \"$@\"\n")
        write_exe(self.tmp / "stub-pixel.sh",
                  "#!/bin/sh\necho \"PIXEL_SH_PYTHONPATH=${PYTHONPATH-unset}\"\n"
                  "echo \"PIXEL_SH_TEST_HC=${TEST_HC-unset}\"\n"
                  "echo \"PIXEL_SH_ARGS=$@\"\nexit 0\n")
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["TEST_HC"] = "/nonexistent/test-hc"
        # Hermetic handoff: direct stub timeout/pixel exec, no real
        # `nix develop` re-entry (the stub make is wrapped by the
        # shared fixture to emulate the production targets).
        env["IN_NIX_SHELL"] = "1"
        env["TIMEOUT_BIN"] = str(stubbin / "timeout")
        self.make_log = make_log
        self.prefix = prefix
        return env

    def _capture_arg(self, log: str) -> Path:
        for line in log.splitlines():
            if "prepare-boot-archive-data" in line:
                for tok in line.split():
                    if tok.startswith("PRODUCTION_BOOT_CAPTURE="):
                        raw = tok.split("=", 1)[1]
                        cap = Path(raw)
                        return cap if cap.is_absolute() else self.repo / cap
        self.fail("no PRODUCTION_BOOT_CAPTURE= arg on the "
                  "prepare-boot-archive-data line:\n%s" % log)

    def _assert_capture_docs(self, log: str) -> None:
        cap = self._capture_arg(log)
        for path in (cap / "docs/X.jstg.json", cap / "GHC.Internal.Prim.Panic.jstg.json"):
            self.assertTrue(path.is_file(), path)
            self.assertGreater(path.stat().st_size, 0, path)
        self.assertFalse((cap / "docs/GHC.Internal.Prim.Panic.jstg.json").exists())

    def test_stage_runs_make_targets_and_recovers_permissions(self) -> None:
        prefix = self.tmp / "prefix"
        install_prefix = self.tmp / "install-prefix"
        receipt = prefix / "demo-bootlib"
        receipt.mkdir(parents=True)
        locked = receipt / "bootlib.index.json"
        locked.write_text("{}\n", encoding="utf-8")
        locked.chmod(0o444)
        env = self._stub_toolchain(prefix)
        env.pop("TEST_HC", None)
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/t",
            env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        log = self.make_log.read_text(encoding="utf-8")
        # Production cutover: capture first, unified install second,
        # retired legacy receipt targets never run.
        self.assertLess(log.index("prepare-boot-archive-data"),
                        log.index("install-demo"), log)
        self.assertIn("BUILD_ROOT=%s" % prefix, log)
        self.assertIn("install-demo", log)
        self.assertIn("PREFIX=%s" % install_prefix, log)
        self.assertIn("EXE_GHC=", log)
        tokens = set(log.replace("=", " ").split())
        self.assertFalse(tokens & {"prepare-demo-stage",
                                   "prepare-boot-archive",
                                   "install-native-envelope"}, log)
        self._assert_capture_docs(log)
        # Jar lanes generate no legacy frontend link.
        self.assertFalse(os.path.lexists(prefix / "frontend"))
        # The read-only staged file survived; staging succeeded
        # alongside it (recovery), and cleanup stays the base's job.
        self.assertTrue(locked.is_file())
        self.assertIn("PIXEL_SH_TEST_HC=%s/bin/jvm-unknown-java25-ghc" % (
            install_prefix,), proc.stdout)
        self.assertIn("PIXEL_SH_PYTHONPATH=", proc.stdout)
        self.assertNotIn("stale-garbage", proc.stdout)

    def test_snapshot_from_without_index_refused(self) -> None:
        prefix = self.tmp / "prefix2"
        env = self._stub_toolchain(prefix)
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--snapshot-from", str(self.tmp), env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("bootlib.index.json", proc.stderr)
        self.assertFalse(self.make_log.exists())

    def test_explicit_snapshot_does_not_replace_fresh_jar_capture(self) -> None:
        prefix = self.tmp / "prefix2"
        snap = self.tmp / "snapshot"
        snap.mkdir()
        (snap / "bootlib.index.json").write_text("{}")
        (snap / "validation-receipt.json").write_text("{}")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix), "--install-prefix", str(self.tmp / "install-prefix2"),
            "--snapshot-from", str(snap), env=self._stub_toolchain(prefix))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        log = self.make_log.read_text(encoding="utf-8")
        self.assertIn("prepare-boot-archive-data", log)
        self.assertIn("install-demo", log)
        self._assert_capture_docs(log)

    def test_existing_install_prefix_refused_fresh_required(self) -> None:
        prefix = self.tmp / "prefix3"
        install_prefix = self.tmp / "install-prefix3"
        old = install_prefix / "bin" / "ghc"
        old.parent.mkdir(parents=True)
        old.write_text("old\n", encoding="utf-8")
        env = self._stub_toolchain(prefix)
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/t3", env=env)
        self.assertNotEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("fresh --install-prefix", proc.stderr)
        self.assertEqual(old.read_text(encoding="utf-8"), "old\n")
        # Refusal precedes any staging make.
        self.assertFalse(self.make_log.exists())


class BootstrapHostAgnosticTest(BootstrapBase):
    """S1 host-agnostic triad: no hardcoded d3/d4/d5 paths.

    * positive (+): the auto-probe selects the first snapshot dir carrying
      BOTH ``validation-receipt.json`` and ``bootlib.index.json``; on the
      non-jar lane (the only lane still running ``ensure_frontend_link``)
      a missing ``${PREFIX}/frontend`` is symlinked to the newest store
      frontend -- jar lanes generate no frontend link (production staging
      supersedes it, see BootstrapStagingTest);
      ``--allow-raw-src-symlink`` opts out of the raw-src refusal; a
      ``--repo-sync-bundle`` pins the probed checkout to bundled master.
    * negative (-): a snapshot dir lacking ``validation-receipt.json`` is
      never auto-selected (seed fallback instead); a missing store glob
      never fails the run.
    * regression: auto-detect is deterministic across runs, the frontend
      symlink is idempotent, and explicit ``GHC_SRC=*raw-src`` stays
      refused without the explicit opt-out flag.
    """

    def _snap(self, name: str, *, receipt: bool = True,
              index: bool = True) -> Path:
        snap = self.tmp / name
        snap.mkdir(exist_ok=True)
        if receipt:
            (snap / "validation-receipt.json").write_text(
                "{}\n", encoding="utf-8")
        if index:
            (snap / "bootlib.index.json").write_text(
                "{}\n", encoding="utf-8")
        return snap

    def _snapshot_from_line(self, proc: subprocess.CompletedProcess) -> str:
        lines = [line for line in proc.stdout.splitlines()
                 if line.startswith("SNAPSHOT_FROM=")]
        self.assertEqual(len(lines), 1, proc.stdout)
        return lines[0]

    def _stub_toolchain(self, prefix: Path) -> dict:
        env = self.base_env()
        stubbin = self.tmp / "s1-stubbin"
        stubbin.mkdir(exist_ok=True)
        make_log = self.tmp / "s1-make.log"
        write_exe(stubbin / "make",
                  "#!/bin/sh\necho \"$@\" >> '%s'\nexit 0\n" % make_log)
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        write_exe(stubbin / "timeout",
                  "#!/bin/sh\nshift\nexec \"$@\"\n")
        write_exe(self.tmp / "s1-stub-pixel.sh",
                  "#!/bin/sh\necho OK args=$@\nexit 0\n")
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "s1-stub-pixel.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["TEST_HC"] = "/nonexistent/test-hc"
        # Hermetic handoff: direct stub timeout/pixel exec (no real
        # `nix develop`); TEST_HC above is the caller's on purpose.
        env["IN_NIX_SHELL"] = "1"
        env["TIMEOUT_BIN"] = str(stubbin / "timeout")
        # Hermetic: never pick up a real host snapshot in staging runs.
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(self.tmp / "s1-no-snap")
        self.make_log = make_log
        return env

    def _git(self, *args: str, env: dict | None = None) -> str:
        proc = subprocess.run(
            ["git", "-C", str(self.repo), *args],
            env=env or self.base_env(),
            capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout.strip()

    # -- positive (+) ----------------------------------------------------

    def test_positive_snapshot_autodetect_selects_first_complete_dir(
            self) -> None:
        bad = self._snap("d3-boot-snap", receipt=False, index=True)
        good_d4 = self._snap("d4-boot-snap")
        self._snap("d5-boot-snap")
        env = self.base_env()
        env["PIXEL_SNAPSHOT_CANDIDATES"] = "%s:%s" % (bad, good_d4)
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self._snapshot_from_line(proc),
                         "SNAPSHOT_FROM=%s" % good_d4)

    def test_positive_frontend_autosymlink_created(self) -> None:
        store = self.tmp / "s1-store" / "zz9-ghc-jvm-frontend-0.1"
        (store / "bin").mkdir(parents=True)
        (store / "bin" / "ghc-jvm-frontend").write_text(
            "#!/bin/sh\n", encoding="utf-8")
        prefix = self.tmp / "s1-prefix"
        env = self._stub_toolchain(prefix)
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / "s1-store" / "*-ghc-jvm-frontend-0.1")
        # Non-jar lane: the only path still running
        # ensure_frontend_link (jar lanes stage production instead).
        proc = self.run_bootstrap(
            "--variant", "stock", "--way", "normal",
            "--prefix", str(prefix),
            "--out-dir", "pixel-out/s1", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        link = prefix / "frontend"
        self.assertTrue(link.is_symlink(),
                        "frontend must be symlinked, got %s" % link)
        self.assertEqual(os.readlink(link), str(store))
        self.assertFalse(self.make_log.exists(),
                         "non-jar frontend linking runs no stage make")

    def test_positive_allow_raw_src_symlink_flag(self) -> None:
        raw = self.tmp / "ghc-9.14-raw-src"
        raw.mkdir()
        (raw / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        env = self.base_env()
        env["GHC_SRC"] = str(raw)
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(self.tmp / "s1-no-snap")
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run",
                                  "--allow-raw-src-symlink", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("accepting raw-src", proc.stderr)

    def test_positive_repo_sync_bundle_pins_master(self) -> None:
        ident = self.base_env()
        (self.repo / "feature.txt").write_text("v2\n", encoding="utf-8")
        subprocess.run(
            ["git", "-C", str(self.repo), "-c", "user.name=t",
             "-c", "user.email=t@t", "add", "feature.txt"],
            check=True, capture_output=True, env=ident, timeout=60)
        subprocess.run(
            ["git", "-C", str(self.repo), "-c", "user.name=t",
             "-c", "user.email=t@t", "commit", "-q", "-m", "v2"],
            check=True, capture_output=True, env=ident, timeout=60)
        head2 = self._git("rev-parse", "HEAD")
        bundle = self.tmp / "master.bundle"
        subprocess.run(
            ["git", "-C", str(self.repo), "bundle", "create",
             str(bundle), "master"],
            check=True, capture_output=True, env=ident, timeout=60)
        (self.repo / "feature.txt").write_text("v3\n", encoding="utf-8")
        subprocess.run(
            ["git", "-C", str(self.repo), "-c", "user.name=t",
             "-c", "user.email=t@t", "commit", "-q", "-a", "-m", "v3"],
            check=True, capture_output=True, env=ident, timeout=60)
        (self.repo / "junk.txt").write_text("junk\n", encoding="utf-8")
        keep = self.repo / ".build" / "keep"
        keep.parent.mkdir(exist_ok=True)
        keep.write_text("warm\n", encoding="utf-8")
        prefix = self.tmp / "s1-prefix-bundle"
        env = self._stub_toolchain(prefix)
        env["PIXEL_CLEAN_REPO_CANDIDATES"] = str(self.repo)
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / "s1-nothing" / "*-ghc-jvm-frontend-0.1")
        plain = self.tmp / "plain"
        plain.mkdir()
        # Non-jar lane: bundle sync/clean precedes variant staging,
        # so pinning is exercised without production staging.
        proc = self.run_bootstrap(
            "--variant", "stock", "--way", "normal",
            "--prefix", str(prefix),
            "--out-dir", "pixel-out/s1b",
            "--repo-sync-bundle", str(bundle), env=env, cwd=plain)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("using clean repo", proc.stderr)
        self.assertIn("synced checkout", proc.stderr)
        self.assertEqual(self._git("rev-parse", "HEAD"), head2)
        self.assertFalse((self.repo / "junk.txt").exists())
        self.assertTrue(keep.is_file())

    # -- negative (-) ----------------------------------------------------

    def test_negative_autoprobe_skips_dir_without_receipt(self) -> None:
        bad = self._snap("d3-boot-snap", receipt=False, index=True)
        env = self.base_env()
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(bad)
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self._snapshot_from_line(proc),
                         "SNAPSHOT_FROM=<seed>")
        self.assertIn("skipping", proc.stderr)

    def test_negative_frontend_missing_store_never_fails(self) -> None:
        prefix = self.tmp / "s1-prefix-missing"
        env = self._stub_toolchain(prefix)
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / "s1-nothing" / "*-ghc-jvm-frontend-0.1")
        # Non-jar lane: ensure_frontend_link with an empty store glob.
        proc = self.run_bootstrap(
            "--variant", "stock", "--way", "normal",
            "--prefix", str(prefix),
            "--out-dir", "pixel-out/s1m", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertFalse(os.path.lexists(prefix / "frontend"))

    # -- regression ------------------------------------------------------

    def test_regression_snapshot_autodetect_deterministic(self) -> None:
        good = self._snap("d5-boot-snap")
        env = self.base_env()
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(good)
        first = self.run_bootstrap("--variant", "temurin-jar",
                                   "--way", "normal", "--dry-run", env=env)
        second = self.run_bootstrap("--variant", "temurin-jar",
                                    "--way", "normal", "--dry-run", env=env)
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(second.returncode, 0, second.stderr)
        self.assertEqual(first.stdout, second.stdout)
        self.assertEqual(self._snapshot_from_line(first),
                         "SNAPSHOT_FROM=%s" % good)

    def test_regression_frontend_symlink_idempotent(self) -> None:
        store = self.tmp / "s1-store-idem" / "aaa-ghc-jvm-frontend-0.1"
        (store / "bin").mkdir(parents=True)
        (store / "bin" / "ghc-jvm-frontend").write_text(
            "#!/bin/sh\n", encoding="utf-8")
        prefix = self.tmp / "s1-prefix-idem"
        prefix.mkdir()
        os.symlink(str(store), prefix / "frontend")
        env = self._stub_toolchain(prefix)
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / "s1-store-idem" / "*-ghc-jvm-frontend-0.1")
        # Non-jar lane: repeated runs reuse the same prefix/link
        # (jar lanes instead require a fresh install prefix per run).
        for _ in range(2):
            proc = self.run_bootstrap(
                "--variant", "stock", "--way", "normal",
                "--prefix", str(prefix),
                "--out-dir", "pixel-out/s1i", env=env)
            self.assertEqual(proc.returncode, 0, proc.stderr)
        link = prefix / "frontend"
        self.assertTrue(link.is_symlink())
        self.assertEqual(os.readlink(link), str(store))

    def test_regression_raw_src_still_refused_without_flag(self) -> None:
        raw = self.tmp / "ghc-9.14-raw-src"
        raw.mkdir()
        (raw / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        env = self.base_env()
        env["GHC_SRC"] = str(raw)
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(self.tmp / "s1-no-snap")
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("raw-src", proc.stderr)


class IngestBase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="a2-ingest-"))
        self.addCleanup(lambda: self._rmtree(self.tmp))
        self.junit = self.tmp / "junit.xml"
        self.junit.write_text(SAMPLE_JUNIT, encoding="utf-8")
        self.local_dir = self.tmp / "local"
        self.catalog = self.tmp / "catalog.json"
        self.catalog.write_text('{"tests": []}\n', encoding="utf-8")
        self.store = self.tmp / "store.json"
        env = {ingest.STORE_ENV_VAR: str(self.store),
               ingest.CATALOG_ENV_VAR: str(self.catalog)}
        self.env_patch = mock.patch.dict(os.environ, env)
        self.env_patch.start()
        self.addCleanup(self.env_patch.stop)

    @staticmethod
    def _rmtree(path: Path) -> None:
        for child in sorted(path.rglob("*"), reverse=True):
            try:
                if child.is_symlink() or child.is_file():
                    child.unlink()
                elif child.is_dir():
                    child.rmdir()
            except OSError:
                pass
        try:
            path.rmdir()
        except OSError:
            pass

    @staticmethod
    def ok_run(argv=None, stdout=""):
        del argv
        return subprocess.CompletedProcess(
            args=[], returncode=0, stdout=stdout, stderr="")

    def run_main(self, argv, run_side_effect=None):
        out, err = io.StringIO(), io.StringIO()
        with mock.patch.object(
                ingest.subprocess, "run",
                side_effect=run_side_effect) as run_mock:
            with redirect_stdout(out), redirect_stderr(err):
                code = ingest.main(argv)
        return code, out.getvalue(), err.getvalue(), run_mock


class IngestPositiveTest(IngestBase):
    """+ valid JUnit ingests with exact counts and a 3-line summary."""

    def test_summarize_junit_exact_tallies(self) -> None:
        tallies = ingest.summarize_junit(self.junit)
        self.assertEqual(tallies, {"testcases": 7, "passed": 2,
                                   "failed": 2, "unexpected_pass": 1,
                                   "skipped": 1, "expected": 1})

    def test_regression_pixel_auto_ingest_forwards_sibling_summary_txt(self) -> None:
        """Regression (cockpit feedback 2026-12-09): sibling summary.txt next
        to junit.xml must be fetched and passed via --runtests-summary."""
        summary_src = self.junit.parent / "summary.txt"
        summary_src.write_text(
            "SUMMARY for test run started at Tue Dec  8 14:36:19 2026\n"
            "4:10:00 spent to go through\n"
            "   10835 total tests\n",
            encoding="utf-8",
        )
        seen = []

        def fake_run(argv, **kwargs):
            seen.append(list(argv))
            return self.ok_run()

        code, _out, _err, _ = self.run_main(
            ["--host", "local", "--remote-junit", str(self.junit),
             "--variant", "temurin-jar", "--way", "normal",
             "--local-dir", str(self.local_dir),
             "--skip-dashboard-refresh"],
            run_side_effect=fake_run,
        )
        self.assertEqual(code, 0)
        ingest_cmd = next(c for c in seen if "ingest" in c)
        self.assertIn("--runtests-summary", ingest_cmd)
        idx = ingest_cmd.index("--runtests-summary")
        self.assertEqual(ingest_cmd[idx + 1], str(self.local_dir / "summary.txt"))
        self.assertIn("SUMMARY for test run",
                      (self.local_dir / "summary.txt").read_text(encoding="utf-8"))

    def test_positive_matrix_ingest_auto_discovers_sibling_summary_txt(self) -> None:
        """Positive (+): testsuite_pixel_matrix.build_store auto-discovers
        sibling summary.txt when --runtests-summary is omitted."""
        from scripts import testsuite_pixel_matrix as tpm

        work = self.tmp / "auto-disc"
        work.mkdir()
        junit = work / "junit.xml"
        junit.write_text(SAMPLE_JUNIT, encoding="utf-8")
        (work / "summary.txt").write_text(
            "SUMMARY for test run started at Tue Dec  8 14:36:19 2026\n"
            "1:00:00 spent to go through\n"
            "       7 total tests\n",
            encoding="utf-8",
        )
        cat = work / "catalog.json"
        cat.write_text(
            json.dumps({
                "schema": tpm.SCHEMA,
                "tests": [{"id": f"s/t{i}", "n": f"t{i}", "s": "s"}
                          for i in range(1, 8)],
            }),
            encoding="utf-8",
        )
        store = tpm.build_runs(
            str(cat),
            runtests_junit=str(junit),
            runtests_summary=None,
            target="temurin-jar",
            way="normal",
            commit="deadbeef9",
        )
        self.assertEqual(len(store["runs"]), 1)
        self.assertIn("SUMMARY for test run started at Tue Dec  8 14:36:19 2026",
                      store["runs"][0].get("summary_text", ""))

    def test_negative_pixel_auto_ingest_succeeds_without_summary_txt(self) -> None:
        """Negative (-): absent or empty sibling summary.txt never fails
        ingest and omits --runtests-summary."""
        summary_src = self.junit.parent / "summary.txt"
        summary_src.write_text("", encoding="utf-8")
        seen = []

        def fake_run(argv, **kwargs):
            seen.append(list(argv))
            return self.ok_run()

        code, _out, _err, _ = self.run_main(
            ["--host", "local", "--remote-junit", str(self.junit),
             "--variant", "temurin-jar", "--way", "normal",
             "--local-dir", str(self.local_dir),
             "--skip-dashboard-refresh"],
            run_side_effect=fake_run,
        )
        self.assertEqual(code, 0)
        ingest_cmd = next(c for c in seen if "ingest" in c)
        self.assertNotIn("--runtests-summary", ingest_cmd)

    def test_short_hash_uniform_9_chars_triad(self) -> None:
        """Triad (+ / - / regression, cockpit feedback 2026-12-09):
        _short_hash renders 12-char and 40-char SHAs at a uniform 9 chars
        so span.uhash aligns with 9-char --short commits."""
        from scripts import testsuite_pixel_matrix as tpm

        # Regression: 12-char stored SHAs (8aec8382272a, beb27862965e) normalize to 9 chars.
        self.assertEqual(tpm._short_hash("8aec8382272a"), "8aec83822")
        self.assertEqual(tpm._short_hash("beb27862965e"), "beb278629")
        # Positive (+): 9-char and 40-char SHAs both yield 9 chars.
        self.assertEqual(tpm._short_hash("9a69ddc67"), "9a69ddc67")
        self.assertEqual(tpm._short_hash("9a69ddc67" + "0" * 31), "9a69ddc67")
        # Negative (-): empty -> '?' and UNBOUND:* preserved verbatim.
        self.assertEqual(tpm._short_hash(""), "?")
        self.assertEqual(tpm._short_hash("UNBOUND:demo"), "UNBOUND:demo")

    def test_local_ingest_emits_json_plus_three_lines(self) -> None:
        seen = []

        def fake_run(argv, **kwargs):
            seen.append(list(argv))
            return self.ok_run()

        code, out, err, _ = self.run_main(
            ["--host", "local", "--remote-junit", str(self.junit),
             "--variant", "temurin-jar", "--way", "normal",
             "--commit", "abc123def456",
             "--local-dir", str(self.local_dir)], fake_run)
        self.assertEqual(code, 0, err)
        result = json.loads(out.strip().splitlines()[0])
        self.assertEqual(result["passed"], 2)
        self.assertEqual(result["failed"], 2)
        self.assertEqual(result["unexpected_pass"], 1)
        self.assertEqual(result["testcases"], 7)
        self.assertTrue(result["ingested"])
        self.assertTrue(result["dashboard_refreshed"])
        lines = err.strip().splitlines()
        self.assertEqual(len(lines), 3, err)
        self.assertIn("temurin-jar/normal", lines[0])
        self.assertIn("PASS 2 FAIL 2 UNEXPECTED_PASS 1", lines[1])
        dest = self.local_dir / "junit.xml"
        self.assertTrue(dest.is_file())
        self.assertEqual(dest.read_text(encoding="utf-8"), SAMPLE_JUNIT)
        kinds = [" ".join(a) for a in seen]
        self.assertTrue(any("testsuite_pixel_matrix.py" in k
                            and "ingest" in k for k in kinds))
        self.assertTrue(any("analyze_pixel_clusters.py" in k
                            for k in kinds))
        self.assertTrue(any("refresh_all_dashboards.py" in k
                            for k in kinds))

    def test_dry_run_executes_no_subprocess(self) -> None:
        def boom(argv, **kwargs):
            raise AssertionError("must not execute: %r" % (argv,))

        code, out, err, _ = self.run_main(
            ["--host", "darwin-3",
             "--remote-junit", "/r/pixel-out/junit.xml",
             "--variant", "graal-jar", "--way", "opt",
             "--local-dir", str(self.local_dir), "--dry-run"], boom)
        self.assertEqual(code, 0, err)
        self.assertIn("HOST=darwin-3", out)
        self.assertIn("VARIANT=graal-jar", out)
        self.assertIn("FETCH:", out)
        self.assertIn("INGEST:", out)
        self.assertIn("CLUSTERS:", out)
        self.assertIn("REFRESH:", out)

    def test_skip_dashboard_refresh(self) -> None:
        seen = []

        def fake_run(argv, **kwargs):
            seen.append(list(argv))
            return self.ok_run()

        code, out, err, _ = self.run_main(
            ["--host", "local", "--remote-junit", str(self.junit),
             "--variant", "temurin-jar", "--way", "normal",
             "--local-dir", str(self.local_dir),
             "--skip-dashboard-refresh"], fake_run)
        self.assertEqual(code, 0, err)
        self.assertFalse(any("refresh_all_dashboards.py" in " ".join(a)
                             for a in seen))
        result = json.loads(out.strip().splitlines()[0])
        self.assertFalse(result["dashboard_refreshed"])
        self.assertIn("dashboard skipped", err.strip().splitlines()[2])

    def test_deltas_measure_against_previous_store(self) -> None:
        self.store.write_text(json.dumps({
            "schema": 1,
            "runs": [{"run_id": "r1", "commit": "old",
                      "timestamp": "2026-01-01T00:00:00+00:00",
                      "target": "temurin-jar", "way": "normal",
                      "outcomes": {"a": "PASS", "b": "FAIL"}}]
        }), encoding="utf-8")

        def fake_run(argv, **kwargs):
            words = list(argv)
            if "ingest" in words:
                self.store.write_text(json.dumps({
                    "schema": 1,
                    "runs": [
                        {"run_id": "r1", "commit": "old",
                         "timestamp": "2026-01-01T00:00:00+00:00",
                         "target": "temurin-jar", "way": "normal",
                         "outcomes": {"a": "PASS", "b": "FAIL"}},
                        {"run_id": "r2", "commit": "new",
                         "timestamp": "2026-01-02T00:00:00+00:00",
                         "target": "temurin-jar", "way": "normal",
                         "outcomes": {"a": "PASS", "b": "PASS",
                                      "c": "UNEXPECTED_PASS"}}]
                }), encoding="utf-8")
            return self.ok_run()

        code, out, err, _ = self.run_main(
            ["--host", "local", "--remote-junit", str(self.junit),
             "--variant", "temurin-jar", "--way", "normal",
             "--local-dir", str(self.local_dir)], fake_run)
        self.assertEqual(code, 0, err)
        result = json.loads(out.strip().splitlines()[0])
        self.assertEqual(result["deltas"],
                         {"passed": 1, "failed": -1, "unexpected_pass": 1})
        self.assertIn("PASS +1 FAIL -1 XPASS +1", err)


class IngestNegativeTest(IngestBase):
    """- corrupt, empty, misaddressed, or failed ingests fail closed."""

    def test_corrupt_xml_refused(self) -> None:
        bad = self.tmp / "bad.xml"
        bad.write_text("<testsuite><testcase", encoding="utf-8")
        with self.assertRaises(ValueError) as ctx:
            ingest.summarize_junit(bad)
        self.assertIn("malformed", str(ctx.exception))

    def test_zero_testcases_refused(self) -> None:
        empty = self.tmp / "empty.xml"
        empty.write_text('<?xml version="1.0"?><testsuite name="x"/>',
                         encoding="utf-8")
        with self.assertRaises(SystemExit) as ctx:
            ingest.main(["--host", "local", "--remote-junit", str(empty),
                         "--variant", "temurin-jar", "--way", "normal",
                         "--local-dir", str(self.local_dir)])
        self.assertIn("zero testcases", str(ctx.exception))

    def test_wrong_root_refused(self) -> None:
        wrong = self.tmp / "wrong.xml"
        wrong.write_text('<?xml version="1.0"?><html/>', encoding="utf-8")
        with self.assertRaises(ValueError) as ctx:
            ingest.summarize_junit(wrong)
        self.assertIn("root", str(ctx.exception))

    def test_unknown_variant_refused(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            ingest.main(["--host", "local",
                         "--remote-junit", str(self.junit),
                         "--variant", "wasmgc", "--way", "normal",
                         "--local-dir", str(self.local_dir)])
        self.assertIn("unknown --variant", str(ctx.exception))

    def test_unknown_way_refused(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            ingest.main(["--host", "local",
                         "--remote-junit", str(self.junit),
                         "--variant", "temurin-jar", "--way", "bogus",
                         "--local-dir", str(self.local_dir)])
        self.assertIn("unknown --way", str(ctx.exception))

    def test_missing_local_file_refused(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            ingest.main(["--host", "local",
                         "--remote-junit", str(self.tmp / "nope.xml"),
                         "--variant", "temurin-jar", "--way", "normal",
                         "--local-dir", str(self.local_dir)])
        self.assertIn("not a file", str(ctx.exception))

    def test_ingest_failure_propagates(self) -> None:
        def fake_run(argv, **kwargs):
            return subprocess.CompletedProcess(
                args=argv, returncode=1, stdout="",
                stderr="ingest: boom")

        with self.assertRaises(SystemExit) as ctx:
            self.run_main(
                ["--host", "local", "--remote-junit", str(self.junit),
                 "--variant", "temurin-jar", "--way", "normal",
                 "--local-dir", str(self.local_dir)], fake_run)
        self.assertIn("pixel-matrix ingest failed", str(ctx.exception))

    def test_rsync_failure_fails_closed_with_explicit_timeout(self) -> None:
        seen = {}

        def fake_run(argv, **kwargs):
            seen["argv"] = list(argv)
            seen["timeout"] = kwargs.get("timeout")
            return subprocess.CompletedProcess(
                args=argv, returncode=23, stdout="",
                stderr="rsync: linkgone")

        with self.assertRaises(SystemExit) as ctx:
            self.run_main(
                ["--host", "darwin-4",
                 "--remote-junit", "/r/pixel-out/junit.xml",
                 "--variant", "temurin-jar", "--way", "normal",
                 "--local-dir", str(self.local_dir)], fake_run)
        self.assertIn("rsync pull from darwin-4 failed",
                      str(ctx.exception))
        self.assertIn("--rsync", seen["argv"])
        self.assertIn("darwin-4:/r/pixel-out/junit.xml", seen["argv"])
        self.assertIsNotNone(seen["timeout"])
        self.assertFalse(any(str(a) == "ssh" for a in seen["argv"]))

    def test_cluster_hard_failure_propagates(self) -> None:
        def fake_run(argv, **kwargs):
            words = list(argv)
            if "analyze_pixel_clusters.py" in " ".join(words):
                return subprocess.CompletedProcess(
                    args=argv, returncode=2, stdout="",
                    stderr="pixel-clusters: error: corrupt store")
            return self.ok_run()

        with self.assertRaises(SystemExit) as ctx:
            self.run_main(
                ["--host", "local", "--remote-junit", str(self.junit),
                 "--variant", "temurin-jar", "--way", "normal",
                 "--local-dir", str(self.local_dir)], fake_run)
        self.assertIn("pixel-cluster analysis failed", str(ctx.exception))

    def test_missing_catalog_refused(self) -> None:
        self.catalog.unlink()
        with self.assertRaises(SystemExit) as ctx:
            ingest.main(["--host", "local",
                         "--remote-junit", str(self.junit),
                         "--variant", "temurin-jar", "--way", "normal",
                         "--local-dir", str(self.local_dir)])
        self.assertIn("missing catalog", str(ctx.exception))


class IngestRegressionTest(IngestBase):
    """regression: each fixed defect stays fixed."""

    def test_regression_empty_junit_never_ingests(self) -> None:
        empty = self.tmp / "empty.xml"
        empty.write_text('<?xml version="1.0"?><testsuite name="x"/>',
                         encoding="utf-8")

        def boom(argv, **kwargs):
            raise AssertionError("ingest must not run: %r" % (argv,))

        with mock.patch.object(ingest.subprocess, "run", side_effect=boom):
            with self.assertRaises(SystemExit) as ctx:
                ingest.main(
                    ["--host", "local", "--remote-junit", str(empty),
                     "--variant", "temurin-jar", "--way", "normal",
                     "--local-dir", str(self.local_dir)])
        self.assertIn("zero testcases", str(ctx.exception))

    def test_regression_missing_baseline_clusters_tolerated(self) -> None:
        def fake_run(argv, **kwargs):
            words = " ".join(str(a) for a in argv)
            if "analyze_pixel_clusters.py" in words:
                return subprocess.CompletedProcess(
                    args=argv, returncode=2, stdout="",
                    stderr="pixel-clusters: error: "
                           "missing stock-oracle baseline")
            return self.ok_run()

        code, out, err, _ = self.run_main(
            ["--host", "local", "--remote-junit", str(self.junit),
             "--variant", "temurin-jar", "--way", "normal",
             "--local-dir", str(self.local_dir)], fake_run)
        self.assertEqual(code, 0, err)
        result = json.loads(out.strip().splitlines()[0])
        self.assertTrue(result["ingested"])
        self.assertIn("not-applicable", result["clusters"])
        self.assertEqual(len(err.strip().splitlines()), 3)


class BootstrapRegressionTest(BootstrapBase):
    """regression: each fixed bootstrap defect stays fixed."""

    def test_regression_raw_src_refused_at_preflight(self) -> None:
        raw = self.tmp / "ghc-9.14-raw-src"
        raw.mkdir()
        (raw / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        env = self.base_env()
        env["GHC_SRC"] = str(raw)
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("raw-src", proc.stderr)

    def test_regression_pythonpath_sanitized_before_nix(self) -> None:
        prefix = self.tmp / "prefix-reg"
        install_prefix = self.tmp / "inst-reg"
        stubbin = self.tmp / "stubbin-reg"
        stubbin.mkdir()
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        write_exe(self.tmp / "stub-pixel-reg.sh",
                  "#!/bin/sh\necho \"SEEN=${PYTHONPATH-unset}\"\nexit 0\n")
        env = self.base_env()
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-reg.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["TEST_HC"] = "/nonexistent/test-hc"
        env["PYTHONPATH"] = "/stale/host/site-packages"
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--prefix", str(prefix),
                                  "--install-prefix", str(install_prefix),
                                  "--out-dir", "pixel-out/reg", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("SEEN=", proc.stdout)
        self.assertNotIn("/stale/host/site-packages", proc.stdout)

    def test_regression_git_identity_configured(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        env = self.base_env()
        name = subprocess.run(
            ["git", "-C", str(self.repo), "config", "user.name"],
            capture_output=True, text=True, env=env,
            timeout=60).stdout.strip()
        self.assertTrue(name)

    def test_regression_install_demo_receives_prefix_and_sets_test_hc(self) -> None:
        prefix = self.tmp / "prefix-install"
        install_prefix = self.tmp / "demo-install-prefix"
        make_log = self.tmp / "make-args.log"
        stubbin = self.tmp / "stubbin-install"
        stubbin.mkdir()
        write_exe(stubbin / "make",
                  f"#!/bin/sh\necho \"$@\" >> {make_log}\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        write_exe(self.tmp / "stub-pixel-install.sh",
                  "#!/bin/sh\necho \"TEST_HC=${TEST_HC-unset}\"\nexit 0\n")
        env = self.base_env()
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-install.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env.pop("TEST_HC", None)
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "opt",
                                  "--prefix", str(prefix),
                                  "--install-prefix", str(install_prefix),
                                  "--out-dir", "pixel-out/inst", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        logged = make_log.read_text(encoding="utf-8")
        lines = logged.splitlines()
        idx_prepare = next(i for i, l in enumerate(lines)
                           if "prepare-boot-archive-data " in l)
        idx_demo = next(i for i, l in enumerate(lines)
                        if "install-demo " in l)
        self.assertLess(idx_prepare, idx_demo)
        self.assertIn(f"BUILD_ROOT={prefix}", lines[idx_prepare])
        self.assertIn(f"EXE_GHC={Path(env['EXE_GHC']).resolve()}",
                      lines[idx_prepare])
        self.assertIn(
            f"install-demo BUILD_ROOT={prefix} PREFIX={install_prefix}",
            logged)
        self.assertIn(f"EXE_GHC={Path(env['EXE_GHC']).resolve()}",
                      lines[idx_demo])
        self.assertIn(
            f"GHC_JVM_PRODUCTION_BOOT_JAR="
            f"{prefix}/boot-archive/boot-archive.jar", lines[idx_demo])
        for legacy in ("native-jar-build", "supervisor-build",
                       "install-native-cli", "install-native-envelope",
                       "install-native-command-mint-receipt",
                       "prepare-demo-stage", "prepare-boot-archive ",
                       "rts-build-fast", "validator-build-fast",
                       "compiler-build-fast"):
            self.assertNotIn(legacy, logged)
        # Jar lanes never generate the legacy frontend link.
        self.assertFalse((prefix / "frontend").exists())
        self.assertEqual(
            (install_prefix / "bin" / "ghc").read_bytes(),
            Path(env["EXE_GHC"]).read_bytes())
        self.assertTrue(
            (install_prefix / "bin" / "jvm-unknown-java25-ghc").is_file()
            or (install_prefix / "bin" / "jvm-unknown-java25-ghc").is_symlink())
        self.assertEqual(
            (install_prefix / "libexec" / "ghc-jvm" / "boot.jar").read_bytes(),
            (prefix / "boot-archive" / "boot-archive.jar").read_bytes())
        self.assertIn(
            f"TEST_HC={install_prefix}/bin/jvm-unknown-java25-ghc",
            proc.stdout)

    def test_regression_bare_ssh_repo_sync_discovers_ghc_pkg_and_src_from_store(self) -> None:
        store = self.tmp / "fake-nix-store"
        wasm_bin = store / "aaa-wasm-ghc-9.14.1" / "bin"
        wasm_bin.mkdir(parents=True)
        write_exe(wasm_bin / "ghc-pkg",
                  "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n")
        real_bin = store / "bbb-ghc-9.14.1" / "bin"
        real_bin.mkdir(parents=True)
        write_exe(real_bin / "ghc-pkg",
                  "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n")
        real_src = make_store_src(store / "ccc-ghc-9.14.1-source")
        bundle = self.tmp / "sync.bundle"
        bundle.write_text("stub\n", encoding="utf-8")
        env = self.base_env()
        # Strip fakebin containing ghc-pkg so PATH mimics bare SSH
        env["PATH"] = (str(self.git_shim_dir("gitbin-store"))
                        + os.pathsep + "/usr/bin:/bin")
        env.pop("GHC_PKG", None)
        env.pop("GHC_SRC", None)
        env["PIXEL_CLEAN_REPO_CANDIDATES"] = str(self.repo)
        env["PIXEL_GHC_PKG_STORE_GLOB"] = str(store / "*-ghc-9.14*/bin/ghc-pkg")
        env["PIXEL_GHC_SRC_STORE_GLOB"] = str(store / "*-ghc-9.14*-source")
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--repo-sync-bundle", str(bundle),
                                  "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(f"GHC_PKG={real_bin / 'ghc-pkg'}", proc.stdout)
        self.assertIn(f"GHC_SRC={real_src}", proc.stdout)
        self.assertNotIn("wasm", proc.stdout)

    def test_regression_bare_ssh_repo_sync_overrides_984_on_path_with_store_914(self) -> None:
        store = self.tmp / "fake-nix-store-984"
        real_bin = store / "bbb-ghc-9.14.1" / "bin"
        real_bin.mkdir(parents=True)
        write_exe(real_bin / "ghc-pkg",
                  "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n")
        real_src = make_store_src(store / "ccc-ghc-9.14.1-source")
        path_984 = self.tmp / "bin984"
        path_984.mkdir()
        write_exe(path_984 / "ghc-pkg",
                  "#!/bin/sh\necho 'GHC package manager version 9.8.4'\n")
        bundle = self.tmp / "sync984.bundle"
        bundle.write_text("stub\n", encoding="utf-8")
        env = self.base_env()
        env["PATH"] = (str(self.git_shim_dir("gitbin-984"))
                        + os.pathsep + f"{path_984}:/usr/bin:/bin")
        env.pop("GHC_PKG", None)
        env.pop("GHC_SRC", None)
        env["PIXEL_CLEAN_REPO_CANDIDATES"] = str(self.repo)
        env["PIXEL_GHC_PKG_STORE_GLOB"] = str(store / "*-ghc-9.14*/bin/ghc-pkg")
        env["PIXEL_GHC_SRC_STORE_GLOB"] = str(store / "*-ghc-9.14*-source")
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "opt",
                                  "--repo-sync-bundle", str(bundle),
                                  "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(f"GHC_PKG={real_bin / 'ghc-pkg'}", proc.stdout)
        self.assertNotIn("9.8.4", proc.stdout)

    def test_regression_stage_receipt_enters_nix_develop_under_bare_ssh(self) -> None:
        prefix = self.tmp / "prefix-nixstage"
        install_prefix = self.tmp / "inst-nixstage"
        nix_log = self.tmp / "nix-calls.log"
        stubbin = self.tmp / "stubbin-nixstage"
        stubbin.mkdir()
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  f"#!/bin/sh\necho \"$@\" >> {nix_log}\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        write_exe(self.tmp / "stub-pixel-nixstage.sh",
                  "#!/bin/sh\necho \"DEMO_CMD=${GHC_JVM_DEMO_CMD-unset}\"\nexit 0\n")
        bundle = self.tmp / "real-sync.bundle"
        subprocess.run(["git", "-C", str(self.repo), "update-ref",
                        "refs/heads/master", "HEAD"],
                       check=True, capture_output=True, timeout=60)
        subprocess.run(["git", "-C", str(self.repo), "bundle", "create",
                        str(bundle), "refs/heads/master"],
                       check=True, capture_output=True, timeout=60)
        env = self.base_env()
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-nixstage.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["PIXEL_CLEAN_REPO_CANDIDATES"] = str(self.repo)
        env.pop("IN_NIX_SHELL", None)
        env.pop("TEST_HC", None)
        env.pop("GHC_JVM_DEMO_CMD", None)
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "opt",
                                  "--prefix", str(prefix),
                                  "--install-prefix", str(install_prefix),
                                  "--repo-sync-bundle", str(bundle),
                                  "--out-dir", "pixel-out/nixstage", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        logged = nix_log.read_text(encoding="utf-8")
        self.assertIn("develop --offline --command", logged)
        self.assertIn("prepare-boot-archive-data", logged)
        self.assertIn("install-demo", logged)
        self.assertNotIn("prepare-demo-stage", logged)
        self.assertIn(
            f"DEMO_CMD={install_prefix}/bin/jvm-unknown-java25-ghc",
            proc.stdout)

    def test_regression_frontend_link_matches_snapshot_sha256(self) -> None:
        import hashlib
        prefix = self.tmp / "prefix-fe"
        install_prefix = self.tmp / "inst-fe"
        store = self.tmp / "fe-store"
        fe_match = store / "aaa-ghc-jvm-frontend-0.1"
        fe_other = store / "zzz-ghc-jvm-frontend-0.1"
        (fe_match / "bin").mkdir(parents=True)
        (fe_other / "bin").mkdir(parents=True)
        match_bin = fe_match / "bin" / "ghc-jvm-frontend"
        other_bin = fe_other / "bin" / "ghc-jvm-frontend"
        match_bin.write_bytes(b"matching-frontend-binary\n")
        other_bin.write_bytes(b"newer-wrong-frontend-binary\n")
        want_sha = hashlib.sha256(match_bin.read_bytes()).hexdigest()
        snap = self.tmp / "snap-fe"
        snap.mkdir()
        (snap / "bootlib.index.json").write_text(
            json.dumps({"profile": {"frontend_sha256": want_sha}}),
            encoding="utf-8")
        (snap / "validation-receipt.json").write_text("{}", encoding="utf-8")
        stubbin = self.tmp / "stubbin-fe"
        stubbin.mkdir()
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        write_exe(self.tmp / "stub-pixel-fe.sh", "#!/bin/sh\nexit 0\n")
        env = self.base_env()
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-fe.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(store / "*-ghc-jvm-frontend-0.1")
        # Frontend auto-link now exists only on the non-jar (native) path;
        # jar lanes install the unified exe and never generate it.
        proc = self.run_bootstrap("--variant", "stock",
                                  "--way", "opt",
                                  "--prefix", str(prefix),
                                  "--install-prefix", str(install_prefix),
                                  "--snapshot-from", str(snap),
                                  "--out-dir", "pixel-out/fe", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        linked = (prefix / "frontend").resolve()
        self.assertEqual(linked, fe_match.resolve())

    def test_regression_stage_production_prepares_then_installs_unified_exe(self) -> None:
        prefix = self.tmp / "prefix-env"
        install_prefix = self.tmp / "inst-env"
        stubbin = self.tmp / "stubbin-env"
        stubbin.mkdir()
        make_log = self.tmp / "make-env.log"
        marker = self.tmp / "pixel-env-ran"
        write_exe(stubbin / "make",
                  f"#!/bin/sh\necho \"$@\" >> {make_log}\n"
                  # run_stage_make always passes PYTHON=... as $1, so the
                  # target must be matched anywhere in "$@" (job-1639 RCA:
                  # matching $1 alone never fired and the failure flag
                  # wrongly exited 0).
                  "for _a in \"$@\"; do\n"
                  "  if [ \"$_a\" = \"prepare-boot-archive-data\" ] && "
                  "[ \"${FAIL_PREPARE:-0}\" = \"1\" ]; then exit 2; fi\n"
                  "  if [ \"$_a\" = \"install-demo\" ] && "
                  "[ \"${FAIL_INSTALL_DEMO:-0}\" = \"1\" ]; then exit 3; fi\n"
                  "done\n"
                  "exit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        write_exe(self.tmp / "stub-pixel-env.sh",
                  f"#!/bin/sh\ntouch {marker}\nexit 0\n")
        env = self.base_env()
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-env.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "opt",
                                  "--prefix", str(prefix),
                                  "--install-prefix", str(install_prefix),
                                  "--out-dir", "pixel-out/env", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(marker.exists())
        lines = make_log.read_text(encoding="utf-8").splitlines()
        idx_prepare = next(i for i, l in enumerate(lines)
                           if "prepare-boot-archive-data " in l)
        idx_demo = next(i for i, l in enumerate(lines)
                        if "install-demo " in l)
        self.assertLess(idx_prepare, idx_demo)
        logged = "\n".join(lines)
        for legacy in ("install-native-envelope", "install-native-cli",
                       "install-native-command-mint-receipt",
                       "native-jar-build", "supervisor-build",
                       "prepare-demo-stage", "rts-build-fast",
                       "validator-build-fast", "compiler-build-fast"):
            self.assertNotIn(legacy, logged)
        self.assertIn("producer=production-boot-jar",
                      (prefix / "boot-archive" / "producer-evidence.txt")
                      .read_text(encoding="utf-8"))
        self.assertEqual(
            (install_prefix / "bin" / "ghc").read_bytes(),
            Path(env["EXE_GHC"]).read_bytes())
        self.assertEqual(
            (install_prefix / "libexec" / "ghc-jvm" / "boot.jar").read_bytes(),
            (prefix / "boot-archive" / "boot-archive.jar").read_bytes())
        alias = install_prefix / "bin" / "jvm-unknown-java25-ghc"
        self.assertTrue(alias.is_symlink() or os.access(alias, os.X_OK))

        # Negative (-): reusing the now-nonempty install prefix refuses
        # before staging, leaving the installed exe byte-identical.
        before = (install_prefix / "bin" / "ghc").read_bytes()
        again = self.run_bootstrap("--variant", "temurin-jar",
                                   "--way", "opt",
                                   "--prefix", str(self.tmp / "prefix-env2"),
                                   "--install-prefix", str(install_prefix),
                                   "--out-dir", "pixel-out/env-again",
                                   env=env)
        self.assertNotEqual(again.returncode, 0)
        self.assertIn("fresh --install-prefix", again.stderr)
        self.assertEqual((install_prefix / "bin" / "ghc").read_bytes(), before)

        # Negative (-): prepare-boot-archive-data failure aborts before
        # install-demo and before pixel.sh (fresh prefixes per run).
        marker.unlink()
        make_log.write_text("", encoding="utf-8")
        bad_env = dict(env, FAIL_PREPARE="1")
        bad_proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "opt",
            "--prefix", str(self.tmp / "prefix-env-bad"),
            "--install-prefix", str(self.tmp / "inst-env-bad"),
            "--out-dir", "pixel-out/env-bad", env=bad_env)
        self.assertNotEqual(bad_proc.returncode, 0)
        bad_log = make_log.read_text(encoding="utf-8")
        self.assertIn("prepare-boot-archive-data", bad_log)
        self.assertNotIn("install-demo ", bad_log)
        self.assertFalse(marker.exists())

        # Negative (-): install-demo failure fails closed before pixel.sh.
        make_log.write_text("", encoding="utf-8")
        bad_demo = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "opt",
            "--prefix", str(self.tmp / "prefix-demo-bad"),
            "--install-prefix", str(self.tmp / "inst-demo-bad"),
            "--out-dir", "pixel-out/demo-bad",
            env=dict(env, FAIL_INSTALL_DEMO="1"))
        self.assertNotEqual(bad_demo.returncode, 0)
        self.assertIn("install-demo ",
                      make_log.read_text(encoding="utf-8"))
        self.assertFalse(marker.exists())

    def test_regression_jar_lane_provisions_chmod600_seatbelt_profiles(self) -> None:
        """Regression (job-1632): jar lanes must provision & export canonical
        caller-owned chmod-600 seatbelt profiles when unset by the caller."""
        prefix = self.tmp / "prefix-sb"
        install_prefix = self.tmp / "inst-sb"
        stubbin = self.tmp / "stubbin-sb"
        stubbin.mkdir()
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        env_dump = self.tmp / "pixel-sb-env.txt"
        write_exe(
            self.tmp / "stub-pixel-sb.sh",
            f"#!/bin/sh\n"
            f"printf 'C=%s\\nR=%s\\n' \"$GHC_JVM_TEST_COMPILER_PROFILE\" \"$GHC_JVM_TEST_RUNTIME_PROFILE\" > {env_dump}\n"
            f"exit 0\n",
        )
        env = self.base_env()
        env.pop("GHC_JVM_TEST_COMPILER_PROFILE", None)
        env.pop("GHC_JVM_TEST_RUNTIME_PROFILE", None)
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-sb.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar",
            "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/sb",
            env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        dumped = dict(
            line.split("=", 1)
            for line in env_dump.read_text(encoding="utf-8").splitlines()
            if "=" in line
        )
        for key, fname in (("C", "compiler.sb"), ("R", "runtime.sb")):
            raw = dumped.get(key, "")
            self.assertTrue(raw.startswith("/"), f"{key} not absolute: {raw!r}")
            p = Path(raw)
            self.assertEqual(str(p), str(p.resolve()), f"{key} not canonical: {raw!r}")
            self.assertTrue(p.is_file(), f"{key} missing: {raw!r}")
            self.assertEqual(p.name, fname)
            self.assertEqual(p.stat().st_uid, os.geteuid())
            self.assertEqual(stat.S_IMODE(p.stat().st_mode), 0o600)
            body_sb = p.read_text(encoding="utf-8")
            self.assertIn("(version 1)", body_sb)
            self.assertIn("(deny default)", body_sb)
            self.assertIn("(deny network*)", body_sb)
            self.assertNotIn("(allow default)", body_sb)
            self.assertFalse(p.is_relative_to(self.repo / "pixel-out"))

    def test_positive_caller_supplied_seatbelt_profiles_preserved(self) -> None:
        """Positive (+): explicit caller seatbelt profiles are forwarded unchanged."""
        prefix = self.tmp / "prefix-sb-pos"
        install_prefix = self.tmp / "inst-sb-pos"
        stubbin = self.tmp / "stubbin-sb-pos"
        stubbin.mkdir()
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        custom_c = (self.tmp / "custom-c.sb").resolve()
        custom_r = (self.tmp / "custom-r.sb").resolve()
        for p in (custom_c, custom_r):
            p.write_text("(version 1)\n(allow default)\n; custom\n", encoding="utf-8")
            p.chmod(0o600)
        env_dump = self.tmp / "pixel-sb-pos-env.txt"
        write_exe(
            self.tmp / "stub-pixel-sb-pos.sh",
            f"#!/bin/sh\n"
            f"printf 'C=%s\\nR=%s\\n' \"$GHC_JVM_TEST_COMPILER_PROFILE\" \"$GHC_JVM_TEST_RUNTIME_PROFILE\" > {env_dump}\n"
            f"exit 0\n",
        )
        env = self.base_env()
        env["GHC_JVM_TEST_COMPILER_PROFILE"] = str(custom_c)
        env["GHC_JVM_TEST_RUNTIME_PROFILE"] = str(custom_r)
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-sb-pos.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar",
            "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/sb-pos",
            env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        dumped = dict(
            line.split("=", 1)
            for line in env_dump.read_text(encoding="utf-8").splitlines()
            if "=" in line
        )
        self.assertEqual(dumped["C"], str(custom_c))
        self.assertEqual(dumped["R"], str(custom_r))
        for p in (custom_c, custom_r):
            self.assertEqual(stat.S_IMODE(p.stat().st_mode), 0o600)
        self.assertIn("; custom", custom_c.read_text(encoding="utf-8"))

    def test_negative_unwritable_seatbelt_dir_fails_closed(self) -> None:
        """Negative (-): if ${INSTALL_PREFIX}/seatbelt cannot be created,
        bootstrap fails closed before invoking pixel.sh."""
        prefix = self.tmp / "prefix-sb-neg"
        install_prefix = self.tmp / "inst-sb-neg"
        install_prefix.mkdir(parents=True)
        (install_prefix / "seatbelt").write_text("blocker-file\n", encoding="utf-8")
        stubbin = self.tmp / "stubbin-sb-neg"
        stubbin.mkdir()
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        marker = self.tmp / "pixel-sb-neg-ran"
        write_exe(
            self.tmp / "stub-pixel-sb-neg.sh",
            f"#!/bin/sh\ntouch {marker}\nexit 0\n",
        )
        env = self.base_env()
        env.pop("GHC_JVM_TEST_COMPILER_PROFILE", None)
        env.pop("GHC_JVM_TEST_RUNTIME_PROFILE", None)
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-sb-neg.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar",
            "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/sb-neg",
            env=env,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("seatbelt profile dir", proc.stderr)
        self.assertFalse(marker.exists())


class BootstrapCoreutilsAutoDiscoverTest(BootstrapBase):
    """Triad for job-1638 (Nix coreutils PATH preemption) and job-1639
    (`PIXEL_AUTO_STORE_DISCOVER=1` Nix wrapping without a bundle).

    * regression: a `/sbin`-shaped `sha256sum` preceding the Nix
      coreutils bin is preempted (the exact job-1638 order), and a bare
      `PIXEL_AUTO_STORE_DISCOVER=1` run without `--repo-sync-bundle`
      stages through `nix develop --offline --command` (the exact
      job-1639 skip).
    * positive (+): a store-glob coreutils candidate is discovered when
      no coreutils dir is on `PATH`, and an in-shell auto-discover run
      stages directly without re-entering Nix.
    * negative (-): with no Nix candidate the run proceeds unrewritten
      (never fails closed at preflight), and without bundle or discover
      flag staging stays direct with no Nix calls.
    """

    def _stub_path_handoff(self, tag: str):
        """Stub toolchain reporting the exec'd `PATH`; hermetic snaps."""
        prefix = self.tmp / ("prefix-%s" % tag)
        install_prefix = self.tmp / ("inst-%s" % tag)
        stubbin = self.tmp / ("stubbin-%s" % tag)
        stubbin.mkdir(exist_ok=True)
        make_log = self.tmp / ("make-%s.log" % tag)
        write_exe(stubbin / "make",
                  "#!/bin/sh\necho \"$@\" >> '%s'\nexit 0\n" % make_log)
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        seen = self.tmp / ("seen-path-%s.txt" % tag)
        write_exe(self.tmp / ("stub-pixel-%s.sh" % tag),
                  "#!/bin/sh\necho \"${PATH}\" > '%s'\nexit 0\n" % seen)
        env = self.base_env()
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / ("stub-pixel-%s.sh" % tag))
        env["MAKE_BIN"] = str(stubbin / "make")
        env["TEST_HC"] = "/nonexistent/test-hc"
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(
            self.tmp / ("no-snap-%s" % tag))
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / ("no-fe-%s" % tag) / "*-ghc-jvm-frontend-0.1")
        return env, prefix, install_prefix, make_log, seen

    # -- regression ------------------------------------------------------

    def test_regression_sbin_sha256sum_preempted_by_nix_coreutils(self) -> None:
        """Pre-fix `command -v sha256sum` picked the `/sbin`-shaped shim
        and `make prepare-boot-archive-data` refused it; post-fix the Nix
        coreutils `bin/` moves ahead of `/sbin` on the handed-off PATH."""
        sbin = self.tmp / "fake-sbin-cu"
        sbin.mkdir()
        write_exe(sbin / "sha256sum", "#!/bin/sh\nexit 0\n")
        cudir = self.tmp / "aaa-coreutils-9.99" / "bin"
        cudir.mkdir(parents=True)
        write_exe(cudir / "sha256sum", "#!/bin/sh\nexit 0\n")
        env, prefix, install_prefix, _, seen = self._stub_path_handoff(
            "cu-reg")
        env["PATH"] = os.pathsep.join(
            [str(sbin), str(cudir), env["PATH"]])
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            self.tmp / "no-cu-store" / "*-coreutils-*")
        probe = subprocess.run(
            ["bash", "-c", "command -v sha256sum"],
            env=env, capture_output=True, text=True, timeout=60)
        self.assertEqual(probe.stdout.strip(), str(sbin / "sha256sum"),
                         "test setup must reproduce the job-1638 order")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/cu-reg", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("selected Nix sha256sum=", proc.stderr)
        seen_dirs = seen.read_text(encoding="utf-8").strip().split(
            os.pathsep)
        self.assertLess(seen_dirs.index(str(cudir)),
                        seen_dirs.index(str(sbin)))

    def test_regression_auto_discover_wraps_nix_develop_without_bundle(
            self) -> None:
        """Pre-fix a bare `PIXEL_AUTO_STORE_DISCOVER=1` run without
        `--repo-sync-bundle` staged directly (Apple Make, no JAVA_HOME);
        post-fix every stage make re-enters `nix develop` and the store
        still supplies the 9.14 toolchain."""
        store = self.tmp / "fake-nix-store-ad"
        real_bin = store / "bbb-ghc-9.14.1" / "bin"
        real_bin.mkdir(parents=True)
        write_exe(real_bin / "ghc-pkg",
                  "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n")
        real_src = make_store_src(store / "ccc-ghc-9.14.1-source")
        toolbin = self.tmp / "toolbin-ad"
        toolbin.mkdir()
        real_git = shutil.which("git")
        self.assertTrue(real_git, "need a working git for the shim")
        os.symlink(real_git, toolbin / "git")
        write_exe(toolbin / "timeout", "#!/bin/sh\nshift\nexec \"$@\"\n")
        nix_log = self.tmp / "nix-ad.log"
        stubbin = self.tmp / "stubbin-ad"
        stubbin.mkdir()
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\necho \"$@\" >> '%s'\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n" % nix_log)
        write_exe(self.tmp / "stub-pixel-ad.sh", "#!/bin/sh\nexit 0\n")
        env = self.base_env()
        env["PATH"] = os.pathsep.join(
            [str(stubbin), str(toolbin), "/usr/bin:/bin"])
        env.pop("GHC_PKG", None)
        env.pop("GHC_SRC", None)
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-ad.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["TEST_HC"] = "/nonexistent/test-hc"
        env["PIXEL_AUTO_STORE_DISCOVER"] = "1"
        env["PIXEL_GHC_PKG_STORE_GLOB"] = str(
            store / "*-ghc-9.14*/bin/ghc-pkg")
        env["PIXEL_GHC_SRC_STORE_GLOB"] = str(
            store / "*-ghc-9.14*-source")
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(self.tmp / "no-snap-ad")
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / "no-fe-ad" / "*-ghc-jvm-frontend-0.1")
        dry = self.run_bootstrap("--variant", "temurin-jar",
                                 "--way", "normal", "--dry-run", env=env)
        self.assertEqual(dry.returncode, 0, dry.stderr)
        self.assertIn("GHC_PKG=%s" % (real_bin / "ghc-pkg"), dry.stdout)
        self.assertIn("GHC_SRC=%s" % real_src, dry.stdout)
        prefix = self.tmp / "prefix-ad"
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(self.tmp / "inst-ad"),
            "--out-dir", "pixel-out/ad", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        logged = nix_log.read_text(encoding="utf-8")
        self.assertIn("develop --offline --command", logged)
        self.assertIn("prepare-boot-archive-data", logged)
        self.assertIn("install-demo", logged)

    # -- positive (+) ----------------------------------------------------

    def test_positive_coreutils_store_glob_discovery(self) -> None:
        """With no coreutils dir on `PATH`, the
        `PIXEL_COREUTILS_STORE_GLOB` candidate is selected and moved
        ahead of the `/sbin`-shaped default."""
        sbin = self.tmp / "fake-sbin-cu-pos"
        sbin.mkdir()
        write_exe(sbin / "sha256sum", "#!/bin/sh\nexit 0\n")
        store = self.tmp / "cu-store" / "zzz-coreutils-9.99" / "bin"
        store.mkdir(parents=True)
        write_exe(store / "sha256sum", "#!/bin/sh\nexit 0\n")
        env, prefix, install_prefix, _, seen = self._stub_path_handoff(
            "cu-pos")
        # Isolate from host coreutils dirs (inside `nix develop` the shell
        # PATH already carries a real Nix coreutils bin, which the PATH
        # scan would rightly prefer over the store glob under test).
        rest = [p for p in env["PATH"].split(os.pathsep)
                if "coreutils" not in p]
        env["PATH"] = os.pathsep.join([str(sbin)] + rest)
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            self.tmp / "cu-store" / "*-coreutils-*/bin/sha256sum")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/cu-pos", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("selected Nix sha256sum='%s'" % (store / "sha256sum"),
                      proc.stderr)
        seen_dirs = seen.read_text(encoding="utf-8").strip().split(
            os.pathsep)
        self.assertLess(seen_dirs.index(str(store)),
                        seen_dirs.index(str(sbin)))

    def test_positive_auto_discover_in_shell_runs_make_directly(self) -> None:
        """Inside `nix develop`, auto-discover staging stays direct: no
        nested `nix develop` re-entry."""
        nix_log = self.tmp / "nix-ad-shell.log"
        stubbin = self.tmp / "stubbin-ad-shell"
        stubbin.mkdir()
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\necho \"$@\" >> '%s'\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n" % nix_log)
        write_exe(self.tmp / "stub-pixel-ad-shell.sh",
                  "#!/bin/sh\nexit 0\n")
        env = self.base_env()
        env["IN_NIX_SHELL"] = "impure"
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-ad-shell.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["TEST_HC"] = "/nonexistent/test-hc"
        env["PIXEL_AUTO_STORE_DISCOVER"] = "1"
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(
            self.tmp / "no-snap-ad-shell")
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / "no-fe-ad-shell" / "*-ghc-jvm-frontend-0.1")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(self.tmp / "prefix-ad-shell"),
            "--install-prefix", str(self.tmp / "inst-ad-shell"),
            "--out-dir", "pixel-out/ad-shell", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertFalse(nix_log.exists(),
                         "in-shell staging must not re-enter nix develop")

    # -- negative (-) ----------------------------------------------------

    def test_negative_coreutils_without_candidate_proceeds_unrewritten(
            self) -> None:
        """A non-Nix `sha256sum` with an empty store glob never fails
        closed at preflight: the run proceeds with the default untouched."""
        sbin = self.tmp / "fake-sbin-cu-neg"
        sbin.mkdir()
        write_exe(sbin / "sha256sum", "#!/bin/sh\nexit 0\n")
        env = self.base_env()
        # Isolate from host coreutils dirs so NEITHER the PATH scan (which
        # inside `nix develop` would find the shell's real Nix bin) NOR
        # the store glob yields a candidate.
        rest = [p for p in env["PATH"].split(os.pathsep)
                if "coreutils" not in p]
        env["PATH"] = os.pathsep.join([str(sbin)] + rest)
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            self.tmp / "no-cu-neg" / "*-coreutils-*")
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn("selected Nix sha256sum", proc.stderr)

    def test_negative_no_discover_no_bundle_runs_make_directly(self) -> None:
        """Without bundle or discover flag, staging stays direct even
        with `nix` on `PATH`: no Nix calls are made."""
        nix_log = self.tmp / "nix-direct.log"
        make_log = self.tmp / "make-direct.log"
        stubbin = self.tmp / "stubbin-direct"
        stubbin.mkdir()
        write_exe(stubbin / "make",
                  "#!/bin/sh\necho \"$@\" >> '%s'\nexit 0\n" % make_log)
        write_exe(stubbin / "nix",
                  "#!/bin/sh\necho \"$@\" >> '%s'\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n" % nix_log)
        write_exe(self.tmp / "stub-pixel-direct.sh",
                  "#!/bin/sh\nexit 0\n")
        env = self.base_env()
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-direct.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["TEST_HC"] = "/nonexistent/test-hc"
        env.pop("PIXEL_AUTO_STORE_DISCOVER", None)
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(
            self.tmp / "no-snap-direct")
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / "no-fe-direct" / "*-ghc-jvm-frontend-0.1")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(self.tmp / "prefix-direct"),
            "--install-prefix", str(self.tmp / "inst-direct"),
            "--out-dir", "pixel-out/direct", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # Stage makes ran directly ...
        staged = make_log.read_text(encoding="utf-8")
        self.assertIn("prepare-boot-archive-data", staged)
        self.assertIn("install-demo", staged)
        # ... and never through `nix develop` (the final pixel.sh handoff
        # alone still re-enters nix outside a shell, per contract).
        nix_calls = (nix_log.read_text(encoding="utf-8")
                     if nix_log.exists() else "")
        self.assertNotIn("prepare-boot-archive-data", nix_calls,
                         "plain staging must not route stage makes via nix")
        self.assertNotIn("install-demo", nix_calls,
                         "plain staging must not route stage makes via nix")


class BootstrapResyncTimeoutTriadTest(BootstrapBase):
    """INV-QUAL-007 triad for the wave-219 job-1635/job-1636 fixes.

    * regression: (1) a ``--repo-sync-bundle`` run whose
      ``git reset --hard`` rewrites ``pixel_remote_bootstrap.sh`` mid-flight
      re-execs the synced script cleanly from byte 0 (the pre-fix image kept
      executing at a stale byte offset and skipped newly added lines, dying
      with ``GHC_JVM_TEST_COMPILER_PROFILE is unset``); a resynced run
      (``PIXEL_BOOTSTRAP_RESYNCED=1``) skips the duplicate fetch/reset; (2) a
      bare checkout with no outer ``timeout`` delegates to
      ``nix develop --offline --command timeout ...`` instead of dying with
      ``exec: timeout: not found``.
    * positive (+): the re-exec preserves every explicit caller flag verbatim
      (``--no-daemon``, ``--timeout-s``, ``--out-dir`` all survive).
    * negative (-): with neither ``timeout`` nor ``nix`` on ``PATH`` the
      handoff fails closed with a clear diagnostic before invoking pixel.sh.
    """

    def _git_env(self) -> dict:
        env = dict(os.environ)
        env["GIT_CONFIG_GLOBAL"] = os.devnull
        env["GIT_CONFIG_SYSTEM"] = os.devnull
        return env

    def _commit_all(self, repo: Path, msg: str) -> str:
        env = self._git_env()
        subprocess.run(["git", "-C", str(repo), "branch", "-M", "master"],
                       check=True, capture_output=True, env=env, timeout=60)
        subprocess.run(["git", "-C", str(repo), "add", "-A"],
                       check=True, capture_output=True, env=env, timeout=60)
        subprocess.run(
            ["git", "-C", str(repo), "-c", "user.name=t",
             "-c", "user.email=t@t", "commit", "-q", "-m", msg],
            check=True, capture_output=True, env=env, timeout=60)
        proc = subprocess.run(
            ["git", "-C", str(repo), "rev-parse", "HEAD"],
            check=True, capture_output=True, text=True,
            env=env, timeout=60)
        return proc.stdout.strip()

    def _stub_hermetic_toolchain(self, tag: str) -> dict:
        """Stub make/timeout/nix/pixel.sh; timeout + nix log their argv.

        The ``nix`` stub emulates what real ``nix develop`` provides for the
        delegation path: after ``--command`` it drops a leading
        ``timeout SECS`` pair (coreutils ``timeout`` lives inside the real dev
        shell) and execs the rest. The argv log is the assertion artifact.
        """
        stubbin = self.tmp / ("stubbin-%s" % tag)
        stubbin.mkdir(exist_ok=True)
        nix_log = self.tmp / ("nix-%s.log" % tag)
        timeout_log = self.tmp / ("timeout-%s.log" % tag)
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "timeout",
                  "#!/bin/sh\n"
                  "echo \"TIMEOUT_SECS=$1\" >> '%s'\nshift\nexec \"$@\"\n"
                  % timeout_log)
        write_exe(stubbin / "nix",
                  "#!/bin/sh\necho \"$@\" >> '%s'\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\n"
                  "if [ \"$1\" = \"timeout\" ]; then shift; shift; fi\n"
                  "exec \"$@\"\n" % nix_log)
        write_exe(self.tmp / ("stub-pixel-%s.sh" % tag),
                  "#!/bin/sh\n"
                  "echo \"PROOF=${PIXEL_REEXEC_PROOF-unset}\"\n"
                  "echo \"PDAEMON=${GHC_JVM_USE_DAEMON-unset}\"\n"
                  "echo \"PARGS=$@\"\n"
                  "exit 0\n")
        env = self.base_env()
        env["PATH"] = (str(stubbin) + os.pathsep + str(self.bindir)
                       + os.pathsep + env.get("PATH", ""))
        env["PIXEL_SH"] = str(self.tmp / ("stub-pixel-%s.sh" % tag))
        env["MAKE_BIN"] = str(stubbin / "make")
        # Hermetic: never pick up a real host snapshot or frontend.
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(self.tmp / ("no-snap-%s" % tag))
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / ("no-fe-%s" % tag) / "*-ghc-jvm-frontend-0.1")
        # Hermetic: never pick up a host store coreutils/timeout (a real
        # /nix/store match would shadow the stub timeout and break the
        # TIMEOUT_SECS / delegation assertions below).
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            self.tmp / ("no-cu-%s" % tag) / "*-coreutils-*")
        env["PIXEL_CLEAN_REPO_CANDIDATES"] = str(self.repo)
        env.pop("IN_NIX_SHELL", None)
        env.pop("GHC_JVM_TEST_COMPILER_PROFILE", None)
        env.pop("GHC_JVM_TEST_RUNTIME_PROFILE", None)
        # Hermetic: never let host Nix coreutils shadow the stub timeout.
        # The job-1638 PATH-order fix moves any *coreutils* dir (PATH-scan
        # hit or store-glob candidate) ahead of the stub bin, so an
        # inherited host coreutils bin -- or the real store glob -- would
        # make `command -v timeout` resolve to the real timeout and leave
        # the stub timeout log empty. Scrub inherited coreutils dirs and
        # void the store glob (found during w233-02 verification as a
        # timeout-kept.log FileNotFoundError).
        env["PATH"] = os.pathsep.join(
            p for p in env["PATH"].split(os.pathsep)
            if "coreutils" not in p)
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            self.tmp / ("no-cu-%s" % tag) / "*-coreutils-*")
        self.nix_log = nix_log
        self.timeout_log = timeout_log
        return env

    def _make_mutating_bundle(self) -> tuple:
        """Commit a copy of the live script, mutate it, bundle master.

        Returns ``(script_copy, bundle, v2_head)``. The working tree is reset
        back to the pre-mutation copy so the test executes the stale image
        while the bundle carries the mutated one -- the exact job-1635 shape.
        """
        dest_dir = self.repo / "scripts"
        dest_dir.mkdir(exist_ok=True)
        copy = dest_dir / "pixel_remote_bootstrap.sh"
        copy.write_text(BOOTSTRAP_SH.read_text(encoding="utf-8"),
                        encoding="utf-8")
        # The copy runs outside the real checkout: freshness checks in
        # _prod_exe_fresh source the sibling _entrypoint_common.sh, so the
        # actual checked helper must sit adjacent in both bundle commits.
        (dest_dir / "_entrypoint_common.sh").write_text(
            (SCRIPTS / "_entrypoint_common.sh").read_text(
                encoding="utf-8"), encoding="utf-8")
        self._commit_all(self.repo, "v1 pre-sync script")
        anchor = 'MAKE_BIN="${MAKE_BIN:-make}"'
        text = copy.read_text(encoding="utf-8")
        self.assertIn(anchor, text)
        copy.write_text(text.replace(
            anchor, anchor + '\nexport PIXEL_REEXEC_PROOF="v2-synced"',
            1), encoding="utf-8")
        v2 = self._commit_all(self.repo, "v2 post-sync script")
        bundle = self.tmp / "mutating.bundle"
        subprocess.run(["git", "-C", str(self.repo), "bundle", "create",
                        str(bundle), "master"],
                       check=True, capture_output=True,
                       env=self._git_env(), timeout=60)
        subprocess.run(["git", "-C", str(self.repo), "reset", "-q", "--hard",
                        "HEAD~1"],
                       check=True, capture_output=True,
                       env=self._git_env(), timeout=60)
        self.assertNotIn("PIXEL_REEXEC_PROOF",
                         copy.read_text(encoding="utf-8"))
        return copy, bundle, v2

    def run_copy(self, script: Path, *argv: str,
                 env: dict | None = None,
                 cwd: Path | None = None) -> subprocess.CompletedProcess:
        if env is None:
            env = self.base_env()
        return subprocess.run(
            ["bash", str(script), *argv],
            cwd=str(cwd or self.repo), env=env,
            capture_output=True, text=True, timeout=180)

    @staticmethod
    def _scrub(path_value: str, names: list) -> str:
        kept = []
        for entry in path_value.split(os.pathsep):
            if not entry or not os.path.isdir(entry):
                continue
            if any(os.path.isfile(os.path.join(entry, name))
                   and os.access(os.path.join(entry, name), os.X_OK)
                   for name in names):
                continue
            kept.append(entry)
        return os.pathsep.join(kept)

    # -- regression ------------------------------------------------------

    def test_regression_repo_sync_reexec_reads_synced_script_from_byte_zero(
            self) -> None:
        """Pre-fix this kept executing the stale byte-offset image after
        ``git reset --hard`` rewrote the script (skipping newly added lines);
        post-fix the synced script is re-execed and its new lines take
        effect (``PROOF=v2-synced`` reaches pixel.sh)."""
        copy, bundle, v2 = self._make_mutating_bundle()
        (self.repo / "junk.txt").write_text("junk\n", encoding="utf-8")
        keep = self.repo / ".build" / "keep"
        keep.parent.mkdir(exist_ok=True)
        keep.write_text("warm\n", encoding="utf-8")
        prefix = self.tmp / "prefix-reexec"
        install_prefix = self.tmp / "inst-reexec"
        env = self._stub_hermetic_toolchain("reexec")
        proc = self.run_copy(
            copy, "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/reexec",
            "--repo-sync-bundle", str(bundle), env=env, cwd=self.repo)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("synced checkout", proc.stderr)
        self.assertIn("re-execing resynced script", proc.stderr)
        self.assertIn("PROOF=v2-synced", proc.stdout)
        self.assertEqual(
            subprocess.run(["git", "-C", str(self.repo), "rev-parse", "HEAD"],
                           check=True, capture_output=True, text=True,
                           env=self._git_env(), timeout=60).stdout.strip(),
            v2)
        self.assertFalse((self.repo / "junk.txt").exists())
        self.assertTrue(keep.is_file())

    def test_regression_resynced_run_skips_duplicate_fetch(self) -> None:
        """A resynced run (``PIXEL_BOOTSTRAP_RESYNCED=1``) must skip the
        fetch/reset block, so a stale ``--repo-sync-bundle`` value left in the
        verbatim argv can never trigger a duplicate sync or a loop."""
        prefix = self.tmp / "prefix-resync-guard"
        install_prefix = self.tmp / "inst-resync-guard"
        env = self._stub_hermetic_toolchain("resync-guard")
        env["PIXEL_BOOTSTRAP_RESYNCED"] = "1"
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/resync-guard",
            "--repo-sync-bundle", str(self.tmp / "no-such.bundle"),
            env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn("synced checkout", proc.stderr)
        self.assertNotIn("re-execing resynced script", proc.stderr)

    def test_regression_helper_scrubs_host_coreutils_timeout_shadow(
            self) -> None:
        """Pre-fix an inherited host ``*coreutils*`` bin dir reached the
        stub toolchain, the job-1638 PATH-order fix moved it ahead of the
        stub bin, ``command -v timeout`` resolved to the imposter, and the
        stub timeout log stayed empty; post-fix the helper scrubs inherited
        coreutils dirs and voids the store glob, so the stub timeout stays
        authoritative and the imposter never runs."""
        host_cu = self.tmp / "host-coreutils-9.99" / "bin"
        host_cu.mkdir(parents=True)
        write_exe(host_cu / "sha256sum", "#!/bin/sh\nexit 0\n")
        shadow = self.tmp / "shadow-timeout.log"
        write_exe(host_cu / "timeout",
                  "#!/bin/sh\necho SHADOWED >> '%s'\nexit 0\n" % shadow)
        with mock.patch.dict(os.environ, {"PATH": str(host_cu)
                                           + os.pathsep
                                           + os.environ.get("PATH", "")}):
            env = self._stub_hermetic_toolchain("scrub")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(self.tmp / "prefix-scrub"),
            "--install-prefix", str(self.tmp / "inst-scrub"),
            "--out-dir", "pixel-out/scrub", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("TIMEOUT_SECS=21600",
                      self.timeout_log.read_text(encoding="utf-8"))
        self.assertFalse(shadow.exists())

    def test_regression_missing_outer_timeout_delegates_inside_nix_develop(
            self) -> None:
        """Pre-fix a bare checkout (no ``timeout`` on ``PATH``) died with
        ``exec: timeout: not found``; post-fix the handoff delegates to
        ``nix develop --offline --command timeout ...``."""
        if os.path.isfile("/opt/homebrew/bin/timeout") and os.access(
                "/opt/homebrew/bin/timeout", os.X_OK):
            self.skipTest("homebrew timeout would satisfy the outer check")
        stubbin = self.tmp / "stubbin-delegate"
        stubbin.mkdir()
        nix_log = self.tmp / "nix-delegate.log"
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\necho \"$@\" >> '%s'\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\n"
                  "if [ \"$1\" = \"timeout\" ]; then shift; shift; fi\n"
                  "exec \"$@\"\n" % nix_log)
        write_exe(self.tmp / "stub-pixel-delegate.sh",
                  "#!/bin/sh\necho DELEGATED-OK\nexit 0\n")
        env = self.base_env()
        env["PATH"] = (str(stubbin) + os.pathsep + str(self.bindir)
                       + os.pathsep
                       + self._scrub(env.get("PATH", ""), ["timeout"]))
        import shutil
        scrubbed = env["PATH"]
        self.assertIsNone(shutil.which("timeout", path=scrubbed),
                          "cannot simulate bare macOS: timeout still on PATH")
        for tool in ("git", "python3", "mkdir"):
            if shutil.which(tool, path=scrubbed) is None:
                self.skipTest("scrubbed PATH lacks %s" % tool)
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-delegate.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(self.tmp / "no-snap-delegate")
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / "no-fe-delegate" / "*-ghc-jvm-frontend-0.1")
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            self.tmp / "no-cu-delegate" / "*-coreutils-*")
        env.pop("IN_NIX_SHELL", None)
        prefix = self.tmp / "prefix-delegate"
        install_prefix = self.tmp / "inst-delegate"
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/delegate", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        logged = nix_log.read_text(encoding="utf-8")
        self.assertIn("develop --offline --command timeout 21600", logged)
        self.assertIn("DELEGATED-OK", proc.stdout)

    # -- positive (+) ----------------------------------------------------

    def test_positive_resync_preserves_explicit_args_verbatim(self) -> None:
        """Explicit caller flags survive the re-exec byte-for-byte."""
        copy, bundle, _ = self._make_mutating_bundle()
        prefix = self.tmp / "prefix-kept"
        install_prefix = self.tmp / "inst-kept"
        env = self._stub_hermetic_toolchain("kept")
        proc = self.run_copy(
            copy, "--variant", "temurin-jar", "--way", "normal",
            "--no-daemon", "--timeout-s", "3600",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/kept",
            "--repo-sync-bundle", str(bundle), env=env, cwd=self.repo)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("TIMEOUT_SECS=3600",
                      self.timeout_log.read_text(encoding="utf-8"))
        self.assertIn("--out-dir pixel-out/kept", proc.stdout)
        self.assertIn("PDAEMON=unset", proc.stdout)

    # -- negative (-) ----------------------------------------------------

    def test_negative_no_timeout_no_nix_fails_closed(self) -> None:
        """With neither ``timeout`` nor ``nix`` available the handoff fails
        closed with a clear diagnostic instead of ``exec: ... not found``,
        and pixel.sh is never invoked."""
        stubbin = self.tmp / "stubbin-noexec"
        stubbin.mkdir()
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        marker = self.tmp / "pixel-must-not-run"
        write_exe(self.tmp / "stub-pixel-noexec.sh",
                  "#!/bin/sh\ntouch '%s'\nexit 0\n" % marker)
        env = self.base_env()
        env["PATH"] = (str(stubbin) + os.pathsep + str(self.bindir)
                       + os.pathsep
                       + self._scrub(env.get("PATH", ""), ["timeout", "nix"]))
        import shutil
        scrubbed = env["PATH"]
        if shutil.which("timeout", path=scrubbed) is not None:
            self.skipTest("cannot simulate missing timeout")
        if shutil.which("nix", path=scrubbed) is not None:
            self.skipTest("cannot simulate missing nix")
        for tool in ("git", "python3", "mkdir"):
            if shutil.which(tool, path=scrubbed) is None:
                self.skipTest("scrubbed PATH lacks %s" % tool)
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-noexec.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(self.tmp / "no-snap-noexec")
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / "no-fe-noexec" / "*-ghc-jvm-frontend-0.1")
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            self.tmp / "no-cu-noexec" / "*-coreutils-*")
        env.pop("IN_NIX_SHELL", None)
        prefix = self.tmp / "prefix-noexec"
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(self.tmp / "inst-noexec"),
            "--out-dir", "pixel-out/noexec", env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("need 'timeout' or 'nix'", proc.stderr)
        self.assertFalse(marker.exists())


class BootstrapGhcSrcRuntestsTriadTest(BootstrapBase):
    """INV-QUAL-007 triad for job-1653 (d3 driverless store source).

    On ``aarch64-darwin-3`` a ``/nix/store/*-ghc-9.14.1-source`` checkout
    carried ``configure.ac``/``VERSION`` but NO
    ``testsuite/driver/runtests.py``, so store auto-discovery selected it
    and ``pixel.sh`` preflight refused it with ``has no
    testsuite/driver/runtests.py``. Post-fix discovery only accepts
    candidates carrying the driver, falls through to the ``*-raw-src``
    auto-link, and fails closed when nothing usable exists.

    * positive (+): a store ``-source`` WITH the driver is chosen directly
      (even past a driverless decoy sorting first); a provisioned
      ``/tmp/ghc-9.14.1-src`` symlink stays accepted when the only store
      ``-source`` match lacks the driver.
    * regression (job-1653): a driverless store ``-source`` is skipped in
      favor of the ``*-raw-src`` auto-link (``/tmp/ghc-9.14.1-src``
      pointing at the valid raw tree).
    * negative (-): driverless ``-source`` AND ``-raw-src`` fail closed at
      bootstrap instead of handing pixel.sh a broken tree.
    """

    def _discover_env(self, store: Path) -> dict:
        env = self.base_env()
        env.pop("GHC_SRC", None)
        env["PIXEL_AUTO_STORE_DISCOVER"] = "1"
        env["PIXEL_GHC_SRC_STORE_GLOB"] = str(
            store / "*-ghc-9.14*-source")
        env["PIXEL_GHC_RAW_SRC_STORE_GLOB"] = str(
            store / "*-ghc-9.14*-raw-src")
        return env

    def _stash_tmp_src_link(self) -> None:
        """Save/restore the host ``/tmp/ghc-9.14.1-src`` auto-link target.

        The raw-src auto-link (and the provisioned-symlink tests) drive the
        fixed ``/tmp`` path, so a pre-existing host link is restored on
        cleanup and a test-created link is removed.
        """
        link = Path("/tmp/ghc-9.14.1-src")
        if link.is_symlink():
            saved: str | None = os.readlink(link)
        elif link.exists():
            self.skipTest("/tmp/ghc-9.14.1-src is not a symlink; "
                          "refusing to touch host state")
            return
        else:
            saved = None

        def _restore() -> None:
            try:
                if link.is_symlink():
                    link.unlink()
                elif link.exists():
                    return
                if saved is not None:
                    os.symlink(saved, link)
            except OSError:
                pass

        self.addCleanup(_restore)

    def _set_tmp_src_link(self, target: Path) -> None:
        link = Path("/tmp/ghc-9.14.1-src")
        if link.is_symlink():
            link.unlink()
        os.symlink(str(target), link)

    # -- positive (+) ----------------------------------------------------

    def test_positive_store_source_with_driver_selected(self) -> None:
        """A driver-carrying ``-source`` wins, even past a driverless decoy
        sorting first in glob order."""
        store = self.tmp / "runtests-store-pos"
        decoy = store / "aaa-ghc-9.14.1-source"
        decoy.mkdir(parents=True)
        (decoy / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        good = make_store_src(store / "zzz-ghc-9.14.1-source")
        env = self._discover_env(store)
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("GHC_SRC=%s" % good, proc.stdout)
        self.assertNotIn("/tmp/ghc-9.14.1-src", proc.stdout)

    # -- regression ------------------------------------------------------

    def test_regression_job1653_driverless_source_skipped_for_raw_src(
            self) -> None:
        """Exact job-1653 shape: the d3 ``-source`` (VERSION, no driver)
        is skipped and the valid ``-raw-src`` tree is auto-linked."""
        self._stash_tmp_src_link()
        store = self.tmp / "runtests-store-reg"
        broken = store / "aaa-ghc-9.14.1-source"
        broken.mkdir(parents=True)
        (broken / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        raw = make_store_src(store / "bbb-ghc-9.14.1-raw-src")
        env = self._discover_env(store)
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("GHC_SRC=/tmp/ghc-9.14.1-src", proc.stdout)
        self.assertIn("auto-linked", proc.stderr)
        link = Path("/tmp/ghc-9.14.1-src")
        self.assertTrue(link.is_symlink())
        self.assertEqual(os.readlink(link), str(raw))

    def test_regression_provisioned_symlink_accepted_despite_driverless_store(
            self) -> None:
        """Line-260 half: a ``/tmp/ghc-9.14.1-src`` symlink to a valid
        tree stays provisioned-accepted while the only store ``-source``
        match lacks the driver; a usable store tree supersedes it."""
        self._stash_tmp_src_link()
        valid = make_store_src(self.tmp / "runtests-valid-tree")
        self._set_tmp_src_link(valid)
        store = self.tmp / "runtests-store-prov"
        broken = store / "aaa-ghc-9.14.1-source"
        broken.mkdir(parents=True)
        (broken / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        env = self.base_env()
        env["GHC_SRC"] = "/tmp/ghc-9.14.1-src"
        env["PIXEL_GHC_SRC_STORE_SUPERSEDE_GLOB"] = str(
            store / "*-ghc-9.14.1-source*")
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("GHC_SRC=/tmp/ghc-9.14.1-src", proc.stdout)
        self.assertIn("accepting provisioned", proc.stderr)
        # Usable store tree present: no provisioned bypass is logged, but
        # the valid symlink still hands off cleanly.
        make_store_src(store / "zzz-ghc-9.14.1-source")
        again = self.run_bootstrap("--variant", "temurin-jar",
                                   "--way", "normal", "--dry-run", env=env)
        self.assertEqual(again.returncode, 0, again.stderr)
        self.assertNotIn("accepting provisioned", again.stderr)
        self.assertIn("GHC_SRC=/tmp/ghc-9.14.1-src", again.stdout)

    # -- negative (-) ----------------------------------------------------

    def test_negative_driverless_source_and_raw_src_fail_closed(
            self) -> None:
        """Driverless ``-source`` AND ``-raw-src`` fail closed at
        bootstrap with the driver named, never a silent broken handoff."""
        store = self.tmp / "runtests-store-neg"
        for name in ("aaa-ghc-9.14.1-source", "bbb-ghc-9.14.1-raw-src"):
            cand = store / name
            cand.mkdir(parents=True)
            (cand / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        env = self._discover_env(store)
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("testsuite/driver/runtests.py", proc.stderr)


class BootstrapNixTimeoutPathOrderTest(BootstrapBase):
    """INV-QUAL-007 triad for the wave-220 job-1663/job-1664/job-1666 fixes.

    * regression (job-1666 + job-1664): a non-symlink profile-wrapper nix
      (`*/profiles/default/bin/nix`, resolving outside `/nix/store/*`) plus
      a bare `PATH` with no `timeout` promotes the pinned
      `PIXEL_NIX_STORE_GLOB` / `PIXEL_COREUTILS_STORE_GLOB` candidates onto
      `PATH` / `TIMEOUT_BIN`, so `stage_production()` runs cleanly through the
      store `nix develop` instead of failing closed in
      `install-tool-runtime-roots` or dying with `exec: timeout: not found`.
    * positive (+): a store `nix` (`*-nix-*/bin/nix`, `-dev` skipped) and a
      store `timeout` (sibling of the `sha256sum`-shaped coreutils glob) are
      discovered and moved ahead of the wrapper and `/sbin`, with the
      `IN_NIX_SHELL` and bare-SSH shapes both covered.
    * negative (-): a broken explicit `PIXEL_TIMEOUT_BIN` fails closed at
      preflight before `pixel.sh` ever runs, and a `-dev`-only nix store
      glob is skipped silently with the run falling back per the existing
      `HAVE_TIMEOUT` contract.
    """

    def _nix_timeout_handoff(self, tag: str):
        """Isolated bare-SSH-like toolchain; fakes control nix/timeout.

        `PATH` carries the stub `make`, the fake `ghc-pkg`, a working `git`
        shim, and `/usr/bin:/bin` (Apple `python3`, no GNU `timeout`, no
        `nix`): the job-1664 bare shape. Callers prepend fake wrapper/`sbin`
        dirs and pin `PIXEL_NIX_STORE_GLOB` / `PIXEL_COREUTILS_STORE_GLOB`
        at fake store trees. The stub `pixel.sh` records its inherited
        `PATH` and `TIMEOUT_BIN` for order assertions.
        """
        prefix = self.tmp / ("prefix-%s" % tag)
        install_prefix = self.tmp / ("inst-%s" % tag)
        stubbin = self.tmp / ("stubbin-%s" % tag)
        stubbin.mkdir(exist_ok=True)
        write_exe(stubbin / "make", "#!/bin/sh\nexit 0\n")
        seen = self.tmp / ("seen-path-%s.txt" % tag)
        write_exe(self.tmp / ("stub-pixel-%s.sh" % tag),
                  "#!/bin/sh\necho \"${PATH}\" > '%s'\n"
                  "echo \"SEEN_TIMEOUT_BIN=${TIMEOUT_BIN-unset}\" >> '%s'\n"
                  "exit 0\n" % (seen, seen))
        env = self.base_env()
        env["PATH"] = os.pathsep.join(
            [str(stubbin), str(self.bindir),
             str(self.git_shim_dir("gitbin-%s" % tag)), "/usr/bin:/bin"])
        env["PIXEL_SH"] = str(self.tmp / ("stub-pixel-%s.sh" % tag))
        env["MAKE_BIN"] = str(stubbin / "make")
        env["TEST_HC"] = "/nonexistent/test-hc"
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(
            self.tmp / ("no-snap-%s" % tag))
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / ("no-fe-%s" % tag) / "*-ghc-jvm-frontend-0.1")
        # Hermetic store pins: each test opts into its fake trees below.
        env["PIXEL_NIX_STORE_GLOB"] = str(
            self.tmp / ("no-nix-%s" % tag) / "*-nix-*/bin/nix")
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            self.tmp / ("no-cu-%s" % tag) / "*-coreutils-*")
        env["PIXEL_PYTHON_STORE_GLOB"] = str(
            self.tmp / ("no-py-%s" % tag) / "*-python3-*")
        env["PIXEL_GHC_PKG_STORE_GLOB"] = str(
            self.tmp / ("no-pkg-%s" % tag) / "*-ghc-9.14*/bin/ghc-pkg")
        env["PIXEL_GHC_SRC_STORE_GLOB"] = str(
            self.tmp / ("no-ghcsrc-%s" % tag) / "*-ghc-9.14*-source")
        return env, prefix, install_prefix, seen

    # -- positive (+) ----------------------------------------------------

    def test_positive_store_nix_and_store_timeout_promoted_ahead(self) -> None:
        """Store `nix` + store `timeout` move ahead of the profile wrapper
        and `/sbin`; a `*-dev*` nix candidate is skipped."""
        # Fake profile wrapper (the job-1663 shape: a NON-SYMLINK nix that
        # `command -v nix` finds first and that resolves outside /nix/store).
        wrapper_bin = self.tmp / "fake-nixvar" / "profiles" / "default" / "bin"
        wrapper_bin.mkdir(parents=True)
        write_exe(wrapper_bin / "nix",
                  "#!/bin/sh\necho WRAPPER-NIX-USED >&2\nexit 3\n")
        # Fake /sbin carrying sha256sum but NO timeout (job-1664 bare shape).
        sbin = self.tmp / "fake-sbin-nt"
        sbin.mkdir()
        write_exe(sbin / "sha256sum", "#!/bin/sh\nexit 0\n")
        # Fake store: a -dev decoy (must be skipped) plus the real nix;
        # coreutils split across two bins so the timeout resolves as the
        # sibling of a sha256sum-shaped PIXEL_COREUTILS_STORE_GLOB match.
        dev_bin = self.tmp / "nt-store" / "aaa-nix-1.0-dev" / "bin"
        dev_bin.mkdir(parents=True)
        write_exe(dev_bin / "nix", "#!/bin/sh\nexit 0\n")
        nix_bin = self.tmp / "nt-store" / "hhh-nix-2.36.0" / "bin"
        nix_bin.mkdir(parents=True)
        write_exe(nix_bin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        cu_bin = self.tmp / "nt-store" / "ccc-coreutils-9.11" / "bin"
        cu_bin.mkdir(parents=True)
        write_exe(cu_bin / "sha256sum", "#!/bin/sh\nexit 0\n")
        tt_bin = self.tmp / "nt-store" / "ttt-coreutils-9.12" / "bin"
        tt_bin.mkdir(parents=True)
        write_exe(tt_bin / "sha256sum", "#!/bin/sh\nexit 0\n")
        write_exe(tt_bin / "timeout", "#!/bin/sh\nshift\nexec \"$@\"\n")
        env, prefix, install_prefix, seen = self._nix_timeout_handoff("nt-pos")
        env["PATH"] = os.pathsep.join(
            [str(wrapper_bin), str(sbin), env["PATH"]])
        env["IN_NIX_SHELL"] = "impure"
        env["PIXEL_NIX_STORE_GLOB"] = str(
            self.tmp / "nt-store" / "*-nix-*/bin/nix")
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            self.tmp / "nt-store" / "*-coreutils-*/bin/sha256sum")
        # Setup reproduces the jobs: wrapper first and non-store, no timeout.
        self.assertEqual(shutil.which("nix", path=env["PATH"]),
                         str(wrapper_bin / "nix"))
        self.assertFalse(os.path.islink(str(wrapper_bin / "nix")))
        self.assertIsNone(shutil.which("timeout", path=env["PATH"]))
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/nt-pos", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("selected Nix store nix='%s'" % (nix_bin / "nix"),
                      proc.stderr)
        self.assertNotIn("aaa-nix-1.0-dev", proc.stderr)
        self.assertNotIn("WRAPPER-NIX-USED", proc.stderr)
        self.assertIn("selected timeout='%s'" % (tt_bin / "timeout"),
                      proc.stderr)
        lines = seen.read_text(encoding="utf-8").strip().splitlines()
        seen_dirs = lines[0].split(os.pathsep)
        self.assertLess(seen_dirs.index(str(nix_bin)),
                        seen_dirs.index(str(wrapper_bin)))
        self.assertLess(seen_dirs.index(str(tt_bin)),
                        seen_dirs.index(str(sbin)))
        self.assertLess(seen_dirs.index(str(cu_bin)),
                        seen_dirs.index(str(sbin)))
        timeout_line = [line for line in lines
                        if line.startswith("SEEN_TIMEOUT_BIN=")]
        self.assertEqual(timeout_line,
                         ["SEEN_TIMEOUT_BIN=%s" % (tt_bin / "timeout")])

    # -- regression ------------------------------------------------------

    def test_regression_wrapper_nix_missing_timeout_promotes_store_globs(
            self) -> None:
        """Exact job-1666 + job-1664 shape: a non-symlink wrapper nix plus a
        bare `PATH` with no `timeout` promotes the pinned store globs onto
        `PATH` / `TIMEOUT_BIN`, and `stage_production()` runs cleanly through
        the store `nix develop` (outside `IN_NIX_SHELL`, bare-SSH shape)."""
        wrapper_bin = (self.tmp / "fake-nixvar-reg"
                       / "profiles" / "default" / "bin")
        wrapper_bin.mkdir(parents=True)
        write_exe(wrapper_bin / "nix",
                  "#!/bin/sh\necho WRAPPER-NIX-USED >&2\nexit 3\n")
        store = self.tmp / "nt-reg-store"
        nix_bin = store / "hhh-nix-2.36.0" / "bin"
        nix_bin.mkdir(parents=True)
        nix_log = self.tmp / "nix-nt-reg.log"
        write_exe(nix_bin / "nix",
                  "#!/bin/sh\necho \"$@\" >> '%s'\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n" % nix_log)
        cu_bin = store / "ccc-coreutils-9.11" / "bin"
        cu_bin.mkdir(parents=True)
        write_exe(cu_bin / "sha256sum", "#!/bin/sh\nexit 0\n")
        tt_bin = store / "ttt-coreutils-9.12" / "bin"
        tt_bin.mkdir(parents=True)
        write_exe(tt_bin / "sha256sum", "#!/bin/sh\nexit 0\n")
        write_exe(tt_bin / "timeout", "#!/bin/sh\nshift\nexec \"$@\"\n")
        pkg_bin = store / "ggg-ghc-9.14.1" / "bin"
        pkg_bin.mkdir(parents=True)
        write_exe(pkg_bin / "ghc-pkg",
                  "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n")
        ghc_src = make_store_src(store / "sss-ghc-9.14.1-source")
        env, prefix, install_prefix, seen = self._nix_timeout_handoff("nt-reg")
        env["PATH"] = os.pathsep.join([str(wrapper_bin), env["PATH"]])
        env.pop("GHC_SRC", None)
        env.pop("GHC_PKG", None)
        env["PIXEL_AUTO_STORE_DISCOVER"] = "1"
        env["PIXEL_NIX_STORE_GLOB"] = str(store / "*-nix-*/bin/nix")
        env["PIXEL_COREUTILS_STORE_GLOB"] = str(
            store / "*-coreutils-*/bin/sha256sum")
        env["PIXEL_GHC_PKG_STORE_GLOB"] = str(
            store / "*-ghc-9.14*/bin/ghc-pkg")
        env["PIXEL_GHC_SRC_STORE_GLOB"] = str(
            store / "*-ghc-9.14*-source")
        # Setup reproduces the jobs: wrapper resolves outside the store and
        # is not a symlink; no timeout exists on the bare PATH.
        nix_probe = shutil.which("nix", path=env["PATH"])
        self.assertEqual(nix_probe, str(wrapper_bin / "nix"))
        self.assertFalse(os.path.islink(nix_probe))
        self.assertNotIn("/nix/store", os.path.realpath(nix_probe))
        self.assertIsNone(shutil.which("timeout", path=env["PATH"]),
                          "test setup must reproduce the job-1664 bare PATH")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/nt-reg", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("selected Nix store nix='%s'" % (nix_bin / "nix"),
                      proc.stderr)
        self.assertIn("selected timeout='%s'" % (tt_bin / "timeout"),
                      proc.stderr)
        self.assertNotIn("WRAPPER-NIX-USED", proc.stderr)
        staged = nix_log.read_text(encoding="utf-8")
        self.assertIn("develop --offline --command", staged)
        self.assertIn("prepare-boot-archive-data", staged)
        self.assertIn("install-demo", staged)
        lines = seen.read_text(encoding="utf-8").strip().splitlines()
        seen_dirs = lines[0].split(os.pathsep)
        self.assertLess(seen_dirs.index(str(nix_bin)),
                        seen_dirs.index(str(wrapper_bin)))
        self.assertIn(str(tt_bin), seen_dirs)
        timeout_line = [line for line in lines
                        if line.startswith("SEEN_TIMEOUT_BIN=")]
        self.assertEqual(timeout_line,
                         ["SEEN_TIMEOUT_BIN=%s" % (tt_bin / "timeout")])

    # -- negative (-) ----------------------------------------------------

    def test_negative_broken_timeout_override_fails_closed(self) -> None:
        """A broken explicit `PIXEL_TIMEOUT_BIN` fails closed at preflight
        with a clear diagnostic; `pixel.sh` never runs (no later rc=127)."""
        env, prefix, _, _ = self._nix_timeout_handoff("nt-neg1")
        env["PIXEL_TIMEOUT_BIN"] = str(self.tmp / "no-such-timeout")
        marker = self.tmp / "pixel-nt-neg1-ran"
        write_exe(self.tmp / "stub-pixel-nt-neg1.sh",
                  "#!/bin/sh\ntouch '%s'\nexit 0\n" % marker)
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-nt-neg1.sh")
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--prefix", str(prefix),
                                  "--out-dir", "pixel-out/nt-neg1", env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("TIMEOUT_BIN", proc.stderr)
        self.assertIn("missing or not executable", proc.stderr)
        self.assertFalse(marker.exists())

    def test_negative_dev_only_nix_glob_skipped_without_promotion(
            self) -> None:
        """A `PIXEL_NIX_STORE_GLOB` matching only `*-dev*` is skipped
        silently: no store nix is promoted and the run still succeeds
        through the working outer timeout per the `HAVE_TIMEOUT` contract."""
        wrapper_bin = self.tmp / "fake-nixvar-neg2" / "bin"
        wrapper_bin.mkdir(parents=True)
        write_exe(wrapper_bin / "nix",
                  "#!/bin/sh\necho MUST-NOT-RUN-NIX >&2\nexit 3\n")
        toolbin = self.tmp / "toolbin-nt-neg2"
        toolbin.mkdir()
        write_exe(toolbin / "timeout", "#!/bin/sh\nshift\nexec \"$@\"\n")
        dev_bin = self.tmp / "nt-neg2-store" / "aaa-nix-1.0-dev" / "bin"
        dev_bin.mkdir(parents=True)
        write_exe(dev_bin / "nix", "#!/bin/sh\nexit 0\n")
        env, prefix, install_prefix, seen = self._nix_timeout_handoff(
            "nt-neg2")
        env["PATH"] = os.pathsep.join(
            [str(wrapper_bin), str(toolbin), env["PATH"]])
        env["IN_NIX_SHELL"] = "impure"
        env["PIXEL_NIX_STORE_GLOB"] = str(
            self.tmp / "nt-neg2-store" / "*-nix-*/bin/nix")
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/nt-neg2", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn("selected Nix store nix=", proc.stderr)
        self.assertNotIn("MUST-NOT-RUN-NIX", proc.stderr)
        lines = seen.read_text(encoding="utf-8").strip().splitlines()
        self.assertIn(str(wrapper_bin), lines[0].split(os.pathsep))
        timeout_line = [line for line in lines
                        if line.startswith("SEEN_TIMEOUT_BIN=")]
        self.assertEqual(timeout_line,
                         ["SEEN_TIMEOUT_BIN=%s" % (toolbin / "timeout")])


class BootstrapMakeExportTriadTest(BootstrapBase):
    """INV-QUAL-007 triad for the job-1667 SIP-gated make fix.

    * regression: with only SIP `/usr/bin/make` on `PATH`, the pinned
      `PIXEL_GNUMAKE_STORE_GLOB` candidate is promoted to the front of
      `PATH` and exported as `MAKE` BEFORE `stage_production()` and the
      `nix develop --offline` handoff (the exact `pixel.sh`
      `entry_resolve_make` "no make" failure shape from `job-1667`).
    * positive (+): an explicit non-SIP caller `MAKE` is preserved
      verbatim (and exported) instead of being overridden.
    * negative (-): an explicit SIP-gated or missing `MAKE` fails closed
      at preflight with a clear diagnostic; `pixel.sh` never runs.
    """

    def _sip_only_env(self, tag: str):
        """Hermetic bare-SSH-like env where `make` means SIP `/usr/bin/make`.

        `PATH` carries the fake `ghc-pkg`, a working `git` shim, and
        `/usr/bin:/bin` only (no `make`/`gmake` anywhere else); callers pin
        `PIXEL_GNUMAKE_STORE_GLOB` at a fake store tree. Mirrors the
        job-1667 remote shape.
        """
        env = self.base_env()
        env["PATH"] = os.pathsep.join(
            [str(self.bindir), str(self.git_shim_dir("gitbin-%s" % tag)),
             "/usr/bin:/bin"])
        env["PIXEL_SNAPSHOT_CANDIDATES"] = str(
            self.tmp / ("no-snap-%s" % tag))
        env["PIXEL_FRONTEND_STORE_GLOB"] = str(
            self.tmp / ("no-fe-%s" % tag) / "*-ghc-jvm-frontend-0.1")
        return env

    # -- regression ----------------------------------------------------

    def test_regression_sip_make_promotes_store_gnumake_and_exports_make(
            self) -> None:
        """Only SIP `make` + the store glob promotes Nix gnumake as `MAKE`.

        Pre-fix the bootstrap handed off with `MAKE` unset, so `pixel.sh`
        `entry_resolve_make` failed closed behind Apple `/usr/bin/make`;
        post-fix the dry-run reports `MAKE=<store gnumake>` and the staged
        handoff inherits it with the store `bin/` ahead of `/usr/bin`.
        """
        store = self.tmp / "make-store"
        make_bin = store / "aaa-gnumake-9.99" / "bin"
        make_bin.mkdir(parents=True)
        write_exe(make_bin / "make", "#!/bin/sh\nexit 0\n")
        env = self._sip_only_env("make-reg")
        env["PIXEL_GNUMAKE_STORE_GLOB"] = str(
            store / "*-gnumake-*/bin/make")
        probe = shutil.which("make", path=env["PATH"])
        self.assertTrue(
            probe is None or probe.startswith(("/usr/bin/", "/bin/",
                                              "/sbin/")),
            "test setup must reproduce the job-1667 SIP-only shape, "
            "got %r" % probe)
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("MAKE=%s" % (make_bin / "make"), proc.stdout)
        self.assertIn("selected Nix make=", proc.stderr)
        # Staging half: the handed-off pixel.sh inherits the export with
        # the store bin/ ahead of /usr/bin (proves BEFORE-handoff export).
        toolbin = self.tmp / "toolbin-make-reg"
        toolbin.mkdir()
        write_exe(toolbin / "timeout", "#!/bin/sh\nshift\nexec \"$@\"\n")
        write_exe(toolbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        seen = self.tmp / "seen-make-reg.txt"
        write_exe(self.tmp / "stub-pixel-make-reg.sh",
                  "#!/bin/sh\necho \"SEEN_MAKE=${MAKE-unset}\" > '%s'\n"
                  "echo \"${PATH}\" >> '%s'\nexit 0\n" % (seen, seen))
        env["PATH"] = os.pathsep.join([str(toolbin), env["PATH"]])
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel-make-reg.sh")
        prefix = self.tmp / "prefix-make-reg"
        install_prefix = self.tmp / "inst-make-reg"
        staged = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--prefix", str(prefix),
            "--install-prefix", str(install_prefix),
            "--out-dir", "pixel-out/make-reg", env=env)
        self.assertEqual(staged.returncode, 0, staged.stderr)
        lines = seen.read_text(encoding="utf-8").strip().splitlines()
        self.assertEqual(lines[0], "SEEN_MAKE=%s" % (make_bin / "make"))
        seen_dirs = lines[1].split(os.pathsep)
        self.assertLess(seen_dirs.index(str(make_bin)),
                        seen_dirs.index("/usr/bin"))

    # -- positive (+) --------------------------------------------------

    def test_positive_explicit_make_preserved(self) -> None:
        """An explicit non-SIP caller `MAKE` is exported verbatim."""
        custom = self.tmp / "custom-make" / "bin"
        custom.mkdir(parents=True)
        write_exe(custom / "make", "#!/bin/sh\nexit 0\n")
        env = self.base_env()
        env["MAKE"] = str(custom / "make")
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("MAKE=%s" % (custom / "make"), proc.stdout)
        self.assertIn("selected explicit make=", proc.stderr)

    # -- negative (-) --------------------------------------------------

    def test_negative_bad_make_override_fails_closed_without_handoff(
            self) -> None:
        """SIP-gated or missing explicit `MAKE` fails closed pre-handoff."""
        cases = [("/bin/sh", "SIP-gated"),
                 (str(self.tmp / "no-such-make"), "missing or not executable")]
        for idx, (bad, match) in enumerate(cases):
            with self.subTest(bad=bad):
                tag = "make-neg%d" % idx
                toolbin = self.tmp / ("toolbin-%s" % tag)
                toolbin.mkdir()
                write_exe(toolbin / "timeout",
                           "#!/bin/sh\nshift\nexec \"$@\"\n")
                write_exe(toolbin / "nix",
                           "#!/bin/sh\n"
                           "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                           "shift\nexec \"$@\"\n")
                marker = self.tmp / ("pixel-%s-ran" % tag)
                write_exe(self.tmp / ("stub-pixel-%s.sh" % tag),
                          "#!/bin/sh\ntouch '%s'\nexit 0\n" % marker)
                env = self._sip_only_env(tag)
                env["PATH"] = os.pathsep.join([str(toolbin), env["PATH"]])
                env["PIXEL_SH"] = str(
                    self.tmp / ("stub-pixel-%s.sh" % tag))
                env["PIXEL_GNUMAKE_STORE_GLOB"] = str(
                    self.tmp / ("no-make-store-%s" % tag)
                    / "*-gnumake-*/bin/make")
                env["MAKE"] = bad
                prefix = self.tmp / ("prefix-%s" % tag)
                proc = self.run_bootstrap(
                    "--variant", "temurin-jar", "--way", "normal",
                    "--prefix", str(prefix),
                    "--out-dir", "pixel-out/%s" % tag, env=env)
                self.assertNotEqual(proc.returncode, 0, bad)
                self.assertIn(match, proc.stderr)
                self.assertIn("MAKE=", proc.stderr)
                self.assertNotIn("handing off", proc.stderr)
                self.assertFalse(marker.exists(),
                                 "pixel.sh must never run on bad MAKE")


if __name__ == "__main__":
    unittest.main()
