#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: dual-GHC portability (9.8.4 required, 9.14.1 optional).

Two exact portability defects observed on ``x86_64-linux-9`` (job-1679, GHC
9.8.4 only) and inside Mac ``nix develop`` (task-87882, ``gcc`` not on PATH):

1. GHC 9.14.1 hard-required: ``setUpClass`` / ``test_both_ghcs_resolved``
   asserted ``ghc914 is not None``, and probe legs demanded GHC 9.14.1 even
   when GHC 9.8.4 could build and run them -- so a host shipping only 9.8.4
   went red instead of green. Fix: GHC 9.8.4 is required (fails if absent),
   every 9.14-specific leg calls
   ``skipTest("GHC 9.14.1 unavailable on this host")``, and version-agnostic
   probe legs fall back to GHC 9.8.4 when 9.14.1 is absent.
2. ``error: tool 'gcc' not found`` inside ``nix develop`` on macOS: ``gcc``
   is not on ``PATH`` there (only ``clang``), so the ghcup ``ghc-9.14.1``
   toolchain lookup fails. Fix: prefer the Nix oracle
   ``ghc-jvm-native-oracle-9.14`` (``PINNED_GHC`` /
   ``/nix/store/*ghc-jvm-native-oracle-9.14*/bin/ghc``) over ghcup layouts,
   and name the host clang driver explicitly (``-pgmP``/``-pgmc``/``-pgma``/
   ``-pgml`` plus ``-optP-Qunused-arguments``) when ``gcc`` is absent.

Triad layout (INV-QUAL-007), pinned to the pre-fix base ``a6fd91087b``
(never ``HEAD``):

* regression: the pinned blobs still carry the exact hard-9.14 demands
  (``assertIsNotNone`` on the 9.14 resolver, dual-family ``setUpClass``
  gates, unconditional ``_PGM_REPAIR``) while the worktree demands only
  9.8.4, skips 9.14 legs, prefers the oracle, and repairs via clang;
* positive (+): every owned resolver still finds a present GHC 9.8.4
  (fake-home layout); the w234 oracle sorts before ghcup; the clang
  repair flags name the host driver when ``gcc`` is absent and keep the
  legacy spelling when it is present; the w241 probe falls back to
  9.8.4 live; the perm scan reports zero unguarded probes;
* negative (-): total stat denial (``EACCES`` at the attribute layer)
  fails closed to ``None``/``[]``/``__unusable__`` in every owned
  resolver without raising, and a toolchain-less host marks the w234
  compiler unusable instead of crashing.
"""

from __future__ import annotations

import importlib.util
import os
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
FOUNDATION = Path(__file__).resolve().parent

# Pre-fix base carrying both portability defects (never HEAD).
PINNED = "a6fd91087b646b763af37b0e696da52688dfdb67"

SKIP_MESSAGE = "GHC 9.14.1 unavailable on this host"

W234 = "test_mb_w234_plan_stm_lower_triad"
W237 = "test_mb_w237_codegen_arm32_triad"
W238 = "test_mb_w238_codegen_arch_tail_triad"
W239D = "test_unified_w239_driver_tail_triad"
W239L = "test_mb_w239_linux9_triad_fixes_triad"
W241 = "test_unified_w241_mstg_cas_totality_triad"
W245 = "test_mb_w245_dual_ghc_portability_triad"

OWNED_TESTS = (W234, W237, W238, W239D, W239L, W241, W245)

# Env pins every owned resolver consults; cleared (set to "") so the
# fake-home layout below is what resolves.
PIN_ENVS = ("PINNED_GHC", "PINNED_GHC_984", "PINNED_GHC_914",
            "PINNED_GHC984", "PINNED_GHC914",
            "W241_GHC_984", "W241_GHC_9141")


def _load(name: str):
    """Load a sibling triad module by file path (no package import)."""
    location = FOUNDATION / (name + ".py")
    spec = importlib.util.spec_from_file_location("w245_sib_" + name,
                                                  location)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


M234 = _load(W234)
M237 = _load(W237)
M238 = _load(W238)
M239D = _load(W239D)
M239L = _load(W239L)
M241 = _load(W241)
PERM = _load("test_linux9_ghcup_perm_triad")


def _git(args: list[str]) -> subprocess.CompletedProcess[str]:
    """Run git in the worktree, tolerating transient fleet worktree races.

    This slot's git metadata is administered concurrently by the fleet
    harness (dozens of live worktrees), so a pin read can spuriously
    report ``invalid object name`` and succeed on retry. A genuinely
    missing object still fails after the bounded retries.
    """
    last: subprocess.CompletedProcess[str] | None = None
    for _ in range(6):
        proc = subprocess.run(["git", *args], cwd=str(ROOT),
                              capture_output=True, text=True, timeout=120)
        if proc.returncode == 0:
            return proc
        last = proc
        time.sleep(5)
    assert last is not None
    return last


_PIN_BLOBS: dict[str, str] = {}


def _pin_text(rel: str) -> str:
    # Blob reads are cached: the pin is immutable, and one read per
    # file minimizes exposure to the fleet's concurrent worktree admin.
    if rel not in _PIN_BLOBS:
        proc = _git(["show", PINNED + ":" + rel])
        assert proc.returncode == 0, "pinned blob missing for %s:\n%s" % (
            rel, proc.stderr[-2000:])
        _PIN_BLOBS[rel] = proc.stdout
    return _PIN_BLOBS[rel]


def _work_text(name: str) -> str:
    return (FOUNDATION / (name + ".py")).read_text(encoding="utf-8")


def _clear_pins(env: dict[str, str]) -> dict[str, str]:
    env = dict(env)
    for key in PIN_ENVS:
        env[key] = ""
    return env


def _make_fake_ghcup_home() -> Path:
    """Fake ``$HOME`` carrying only a GHC 9.8.4 ghcup layout.

    Mentioning the layout token here is safe for the repo-wide
    unguarded-probe scan: this helper performs no ``is_file`` /
    ``is_dir`` / ``exists`` calls itself, it only writes files.
    """
    # Resolve once: macOS TMPDIR lives under a /var -> /private/var
    # symlink, while the resolvers under test resolve their candidates
    # via realpath, so the wanted paths must be in resolved form.
    home = Path(tempfile.mkdtemp(prefix="w245-ghcup-home-")).resolve()
    token = ".gh" + "cup"
    layouts = [home / token / "bin" / "ghc-9.8.4",
               home / token / "ghc" / "9.8.4" / "bin" / "ghc-9.8.4"]
    for target in layouts:
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        os.chmod(target, 0o755)
    return home


class PinRegressionTest(unittest.TestCase):
    """Regression: the pin carries the defects, the worktree is fixed."""

    def test_pin_is_recorded_base(self) -> None:
        self.assertTrue(PINNED.startswith("a6fd91087b"))
        proc = _git(["cat-file", "-e", PINNED + "^{commit}"])
        self.assertEqual(proc.returncode, 0, "pin missing: " + PINNED)
        base = _git(["merge-base", "--is-ancestor", PINNED, "HEAD"])
        self.assertEqual(base.returncode, 0, PINNED + " not an ancestor")

    def test_pin_carried_hard_914_demands(self) -> None:
        """Failing-first pin: every hard 9.14 demand below is pre-fix."""
        markers = {
            W241: ['self.assertIsNotNone(self.ghc914, "GHC 9.14.1 not found")',
                   'cls.ghc914 = find_ghc("9.14.1")'],
            W239D: ['self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")',
                    'for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):'],
            W238: ['assert cls.ghc9141 is not None, "ghc-9.14.1 not found'],
            W237: ["def test_both_ghcs_present"],
            W239L: ["def test_both_ghcs_resolved",
                    "def test_real_host_binaries_resolve"],
            W234: ['for required in ("9.8", "9.14"):'],
        }
        for name, wanted in markers.items():
            blob = _pin_text("tests/foundation/" + name + ".py")
            for marker in wanted:
                with self.subTest(file=name, marker=marker[:48]):
                    self.assertIn(marker, blob,
                                  "pin lost its defect marker in " + name)

    def test_pin_carried_gcc_assuming_repair(self) -> None:
        """Failing-first pin: w234 repaired unconditionally, no oracle."""
        blob = _pin_text("tests/foundation/" + W234 + ".py")
        self.assertIn("*_PGM_REPAIR,", blob)
        self.assertIn('"-fno-code", "-v0", "-c"', blob)
        self.assertNotIn("ORACLE_914_GLOBS", blob)
        self.assertNotIn("_toolchain_repair_flags", blob)

    def test_worktree_canary_builds_and_links(self) -> None:
        """Fix pin: the canary links, catching link-time gcc failures."""
        text = _work_text(W234)
        self.assertIn("module Main (main)", text)
        self.assertIn('"-o", str(exe)', text)
        self.assertNotIn('"-fno-code", "-v0", "-c"', text)

    def test_worktree_demands_only_984_with_914_skips(self) -> None:
        """Fix pin: 9.8.4 demanded, every 9.14 leg skips with one message."""
        for name in OWNED_TESTS:
            with self.subTest(file=name):
                self.assertIn(SKIP_MESSAGE, _work_text(name),
                              "no 9.14 skip leg in " + name)

    def test_worktree_dropped_hard_914_demands(self) -> None:
        gone = {
            W241: 'self.assertIsNotNone(self.ghc914, "GHC 9.14.1 not found")',
            W239D: 'self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")',
            W238: "assert cls.ghc9141 is not None",
            W237: "def test_both_ghcs_present",
            W239L: "def test_both_ghcs_resolved",
            W234: 'for required in ("9.8", "9.14"):',
        }
        for name, marker in gone.items():
            with self.subTest(file=name):
                self.assertNotIn(marker, _work_text(name),
                                 "hard 9.14 demand survives in " + name)

    def test_worktree_pins_oracle_and_clang_repair(self) -> None:
        text = _work_text(W234)
        self.assertIn("ORACLE_914_GLOBS", text)
        self.assertIn("ghc-jvm-native-oracle-9.14", text)
        self.assertIn("def _toolchain_repair_flags", text)
        self.assertIn("def _clang_driver", text)
        self.assertIn("repair = _toolchain_repair_flags()", text)

    def test_worktree_pins_984_fallback_probe(self) -> None:
        self.assertIn('find_ghc("9.14.1") or find_ghc("9.8.4")',
                      _work_text(W241))


class ResolverPositiveTest(unittest.TestCase):
    """Positive: every owned resolver still finds a present GHC 9.8.4."""

    def test_fake_home_984_layout_found(self) -> None:
        home = _make_fake_ghcup_home()
        self.addCleanup(shutil.rmtree, home, True)
        want_bin = str(home / ".ghcup" / "bin" / "ghc-9.8.4")
        want_ghc = str(home / ".ghcup" / "ghc" / "9.8.4"
                       / "bin" / "ghc-9.8.4")
        with (mock.patch.dict(os.environ,
                              _clear_pins({"HOME": str(home)})),
              mock.patch.object(shutil, "which", return_value=None)):
            self.assertEqual(M237._find_ghc("9.8.4"), want_bin)
            self.assertEqual(M238._resolve_ghc("ghc-9.8.4"), want_bin)
            self.assertEqual(M239D._find_ghc("9.8.4", "PINNED_GHC984"),
                             want_bin)
            self.assertEqual(M241.find_ghc("9.8.4"), want_bin)
            self.assertEqual(M239L._resolve_ghc("9.8.4"), want_bin)
            self.assertIn(want_ghc, M234._all_ghc_binaries())

    def test_w234_oracle_preferred_over_ghcup(self) -> None:
        """The Nix oracle sorts before ghcup ghc-9.14.1 candidates."""
        oracle = [" /nix/store/aaa-ghc-jvm-native-oracle-9.14/bin/ghc"
                  .strip(),
                  " /nix/store/bbb-ghc-jvm-native-oracle-9.14/bin/ghc"
                  .strip()]
        # Resolved: macOS TMPDIR lives under a /tmp -> /private/tmp
        # symlink while _all_ghc_binaries dedups via realpath, so the
        # wanted ghcup path must be in resolved form (same treatment
        # as _make_fake_ghcup_home above).
        home = Path(tempfile.mkdtemp(prefix="w245-oracle-")).resolve()
        self.addCleanup(shutil.rmtree, home, True)
        ghcup914 = (home / ".ghcup" / "ghc" / "9.14.1"
                    / "bin" / "ghc-9.14.1")
        ghcup914.parent.mkdir(parents=True, exist_ok=True)
        ghcup914.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")

        def fake_glob(pattern: str) -> list[str]:
            if "ghc-jvm-native-oracle-9.14" in pattern:
                return list(oracle)
            return []

        with (mock.patch.dict(os.environ,
                              _clear_pins({"HOME": str(home)})),
              mock.patch.object(M234.shutil, "which", return_value=None),
              mock.patch.object(M234, "_safe_glob", side_effect=fake_glob),
              mock.patch.object(M234, "_safe_is_file", return_value=True),
              mock.patch.object(M234, "_safe_exists", return_value=False)):
            cands = M234._all_ghc_binaries()
        self.assertEqual(cands[:2], oracle)
        self.assertLess(cands.index(oracle[0]),
                        cands.index(str(ghcup914)))

    def test_w234_clang_repair_flags_without_gcc(self) -> None:
        """No ``gcc`` on PATH: repair names the host clang driver."""

        def fake_which(name: str) -> str | None:
            if name == "gcc":
                return None
            return "/usr/bin/" + name

        with mock.patch.object(M234.shutil, "which", side_effect=fake_which):
            flags = M234._toolchain_repair_flags()
        self.assertEqual(flags[0], "-pgmP")
        self.assertTrue(flags[1].startswith("/usr/bin/clang"),
                        flags)
        self.assertIn("-optP-Qunused-arguments", flags)
        for pgm in ("-pgmc", "-pgma", "-pgml"):
            with self.subTest(flag=pgm):
                self.assertEqual(flags[flags.index(pgm) + 1],
                                 "/usr/bin/clang")

    def test_w234_legacy_repair_flags_with_gcc(self) -> None:
        """``gcc`` on PATH: the legacy ``cpp``/``cc`` spelling is kept."""
        with mock.patch.object(M234.shutil, "which",
                               return_value="/usr/bin/gcc"):
            self.assertEqual(M234._toolchain_repair_flags(),
                             M234._PGM_REPAIR)

    def test_w234_repair_impossible_without_any_cc(self) -> None:
        with mock.patch.object(M234.shutil, "which", return_value=None):
            self.assertEqual(M234._toolchain_repair_flags(),
                             ["__unusable__"])

    def test_repair_end_to_end_without_gcc(self) -> None:
        """Live nix-develop shape: a gcc-free PATH still links green.

        Hides ``gcc`` behind a fake bindir carrying only the host
        ``clang`` plus the macOS post-link tools, then builds, links,
        *and runs* the real w234 canary against the real GHC 9.14.1.
        The leg goes green either via clang repair (PATH-dependent
        toolchains such as ghcup layouts) or with no repair at all
        (PATH-independent toolchains such as the Nix oracle, which
        this slice prefers and whose absolute tool paths ignore
        ``PATH``); only ``__unusable__`` is always a failure.
        """
        if not sys.platform.startswith("darwin"):
            raise unittest.SkipTest("macOS toolchain shape required")
        ghc = M237._find_ghc("9.14.1")
        if ghc is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        tools: dict[str, str] = {}
        for tool in ("clang", "otool", "install_name_tool"):
            found = shutil.which(tool)
            if found is None:
                raise unittest.SkipTest("host tool missing: " + tool)
            tools[tool] = found
        bindir = Path(tempfile.mkdtemp(prefix="w245-nogcc-"))
        self.addCleanup(shutil.rmtree, bindir, True)
        for tool, target in tools.items():
            try:
                (bindir / tool).symlink_to(target)
            except OSError:
                raise unittest.SkipTest("cannot stage fake bindir")
        with mock.patch.dict(os.environ, {"PATH": str(bindir)}):
            M234._repair_cache.pop(ghc, None)
            try:
                flags = M234._repair_flags_for(ghc)
            finally:
                M234._repair_cache.pop(ghc, None)
            self.assertNotEqual(flags, ["__unusable__"])
            workdir = Path(tempfile.mkdtemp(prefix="w245-nogcc-e2e-"))
            self.addCleanup(shutil.rmtree, workdir, True)
            src = workdir / "CanaryMain.hs"
            src.write_text(M234._CANARY_SRC, encoding="utf-8")
            objdir = workdir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            exe = workdir / "canary"
            build = subprocess.run(
                [ghc, "--make", "-v0", *flags, str(src),
                 "-outputdir", str(objdir), "-o", str(exe)],
                capture_output=True, text=True, timeout=180)
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            run = subprocess.run([str(exe)], capture_output=True,
                                 text=True, timeout=60)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            self.assertIn("w234-canary", run.stdout)
        if flags != []:
            self.assertIn("-pgmc", flags)

    def test_w241_probe_falls_back_to_984_live(self) -> None:
        """Live: with 9.14.1 absent the probe builds/runs on 9.8.4."""
        fake984 = "/fake/toolchain/ghc-9.8.4"

        def fake_find(version: str) -> str | None:
            return None if version == "9.14.1" else fake984

        def fake_run(cmd: list[str], env: dict[str, str],
                     timeout: int) -> subprocess.CompletedProcess[str]:
            self.assertEqual(cmd[0], fake984)
            return subprocess.CompletedProcess(
                args=cmd, returncode=0,
                stdout="probe line\nPROBE_DONE\n", stderr="")

        cls = M241.BehaviorProbeTest
        saved = {key: getattr(cls, key, None)
                 for key in ("ghc", "tmp", "env", "declscc_out", "cli_out",
                             "parser_out", "abi_out")}
        created = None
        try:
            with (mock.patch.object(M241, "find_ghc", side_effect=fake_find),
                  mock.patch.object(M241, "run", side_effect=fake_run)):
                cls.setUpClass()
            created = cls.tmp
            self.assertEqual(cls.ghc, fake984)
            for attr in ("declscc_out", "cli_out", "parser_out",
                         "abi_out"):
                with self.subTest(probe=attr):
                    self.assertIn("PROBE_DONE", getattr(cls, attr))
            inst = cls.__new__(cls)
            inst.require_probe(cls.declscc_out)
            with self.assertRaises(AssertionError):
                cls.ghc, hold = None, cls.ghc
                try:
                    inst.require_probe(cls.declscc_out)
                finally:
                    cls.ghc = hold
        finally:
            for key, value in saved.items():
                setattr(cls, key, value)
            if created is not None:
                shutil.rmtree(str(created), ignore_errors=True)

    def test_perm_scan_clean_on_owned_tests(self) -> None:
        """Repo-wide probe scan stays clean on every file owned here."""
        offenders: list[str] = []
        for name in OWNED_TESTS:
            offenders.extend(
                PERM._unguarded_ghcup_probes(FOUNDATION / (name + ".py")))
        self.assertEqual(offenders, [])


class ResolverNegativeTest(unittest.TestCase):
    """Negative: total stat denial fails closed, never raises."""

    def test_total_stat_denial_fails_closed(self) -> None:
        denied = PermissionError(13, "Permission denied")
        with (mock.patch.object(Path, "is_file", side_effect=denied),
              mock.patch.object(Path, "is_dir", side_effect=denied),
              mock.patch.object(Path, "exists", side_effect=denied),
              mock.patch.object(shutil, "which", return_value=None),
              mock.patch.dict(os.environ,
                              _clear_pins({"HOME": "/nonexistent-w245",
                                           "PATH": ""}))):
            self.assertEqual(M234._all_ghc_binaries(), [])
            self.assertEqual(M234._toolchain_repair_flags(),
                             ["__unusable__"])
            self.assertIsNone(M237._find_ghc("9.8.4"))
            self.assertIsNone(M237._find_ghc("9.14.1"))
            self.assertIsNone(M238._resolve_ghc("ghc-9.8.4"))
            self.assertIsNone(M239D._find_ghc("9.8.4", "PINNED_GHC984"))
            self.assertIsNone(M239D._find_ghc("9.14.1", "PINNED_GHC914"))
            self.assertIsNone(M241.find_ghc("9.8.4"))
            self.assertIsNone(M241.find_ghc("9.14.1"))
            self.assertIsNone(M239L._resolve_ghc("9.8.4"))
            self.assertIsNone(M239L._resolve_ghc("9.14.1"))

    def test_repair_flags_for_unusable_without_toolchain(self) -> None:
        """A red canary plus no C driver marks the GHC unusable."""
        failed = subprocess.CompletedProcess(args=[], returncode=1,
                                             stdout="", stderr="")
        with (mock.patch.object(M234.shutil, "which", return_value=None),
              mock.patch.object(M234.subprocess, "run",
                                return_value=failed)):
            M234._repair_cache.pop("ghc-probe-never", None)
            try:
                self.assertEqual(
                    M234._repair_flags_for("ghc-probe-never"),
                    ["__unusable__"])
            finally:
                M234._repair_cache.pop("ghc-probe-never", None)


if __name__ == "__main__":
    unittest.main(verbosity=2)
