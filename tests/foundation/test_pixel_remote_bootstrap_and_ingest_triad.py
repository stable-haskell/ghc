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
"""

from __future__ import annotations

import io
import json
import os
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
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP)


def make_git_repo(root: Path) -> str:
    env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull,
               GIT_CONFIG_SYSTEM=os.devnull)
    subprocess.run(["git", "init", "-q", str(root)],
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
                if child.is_symlink() or child.is_file():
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
        env["GIT_CONFIG_GLOBAL"] = os.devnull
        env["GIT_CONFIG_SYSTEM"] = os.devnull
        return env

    def run_bootstrap(self, *argv: str, env: dict | None = None,
                      cwd: Path | None = None) -> subprocess.CompletedProcess:
        if env is None:
            env = self.base_env()
        return subprocess.run(
            ["bash", str(BOOTSTRAP_SH), *argv],
            cwd=str(cwd or self.repo), env=env,
            capture_output=True, text=True, timeout=120)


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
    """+ non-dry-run stages receipts idempotently; bad snapshots refuse."""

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
        write_exe(self.tmp / "stub-pixel.sh",
                  "#!/bin/sh\necho \"PIXEL_SH_PYTHONPATH=${PYTHONPATH-unset}\"\n"
                  "echo \"PIXEL_SH_TEST_HC=${TEST_HC-unset}\"\n"
                  "echo \"PIXEL_SH_ARGS=$@\"\nexit 0\n")
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        env["TEST_HC"] = "/nonexistent/test-hc"
        self.make_log = make_log
        self.prefix = prefix
        return env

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
        self.assertIn("prepare-demo-stage", log)
        self.assertIn("prepare-boot-archive", log)
        self.assertIn("install-demo BUILD_ROOT=%s PREFIX=%s" % (
            prefix, install_prefix), log)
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
        self.assertIn(f"install-demo BUILD_ROOT={prefix} PREFIX={install_prefix}",
                      logged)
        self.assertIn(
            f"native-jar-build supervisor-build install-native-cli "
            f"BUILD_ROOT={prefix} PREFIX={install_prefix} "
            f"NATIVE_CMD_NAME=jvm-unknown-java25-ghc",
            logged)
        self.assertIn(
            f"TEST_HC={install_prefix}/bin/jvm-unknown-java25-ghc",
            proc.stdout)


if __name__ == "__main__":
    unittest.main()
