# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: packaged ``+RTS -K<size>`` stack-limit support (w182).

Live ``testsuite-pixel`` failure: rows carrying ``+RTS -K8k -RTS``
(e.g. ``T3677``) died in ``scripts/ghc_testsuite_target_wrapper.py``
with ``UNSUPPORTED: effective -K8k control is unsupported by the
packaged runtime``. The unpackaged lane already honored ``-K`` (see
``scripts/run_conformance.py`` mapping it to ``Main --stack-limit``
slots); the packaged JAR lane dropped it on the floor.

Contract (INV-TEST-001..003 -- no genuine refusal weakened):

* ``-K<size>`` (GHC ``decodeSize`` byte suffixes ``B/b/K/k/M/m/G/g/T/t``
  or plain bytes) maps to ``-Dghcjvm.rts.stackLimit=<slots>`` with
  bytes ``// 8`` slots, clamped up to ``>= 1`` slot; at most one
  ``-K`` per invocation. ``JarMain`` resolves the property (unset
  keeps ``Abi.DEFAULT_STACK_LIMIT``) and ``Main.runPackaged`` enforces
  it on the same explicit-stack path, refusing ``<= 0`` fail-closed
  with ``EXIT_LOAD``.
* Everything else observable stays refused: ``-M``, ``-t``/``-s``/
  ``-S``/``-T``, ``-C``, ``-k``, malformed ``-K`` (``-K0``, ``-K-1``,
  ``-Kfoo``, bare ``-K``, ``-K8w``, duplicate ``-K``, over-int
  ``-K``), unknown tokens, and bad brackets.

* regression: the exact T3677 bracket maps to 1024 slots with program
  args intact;
* positive (+): the full suffix grammar maps (cross-checked against
  ``conformance_lib.k_flag_slots`` on their shared shapes), markers
  after ``--`` pass through, and the live JVM legs drive the real
  ``Fiber`` enforcement -- 1024 slots fault cleanly with
  ``stack limit exceeded`` (never a host ``StackOverflowError``)
  while the default limit absorbs the same depth;
* negative (-): every malformed/unobservable shape refuses, and the
  live JVM legs show malformed/non-positive properties and
  non-positive ``runPackaged`` limits failing closed (``EXIT_LOAD``).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_target_wrapper as wrapper

try:
    import conformance_lib as conformance_lib
except BaseException:  # pragma: no cover - scripts layout owns the module
    conformance_lib = None


def _refused_rts(args: list[str]) -> str:
    with unittest.TestCase().assertRaises(wrapper.Refused) as ctx:
        wrapper.translate_rts_args(list(args))
    return str(ctx.exception)


def _find_java() -> str | None:
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    cands = sorted(Path("/nix/store").glob("*-temurin-bin-25*/bin/java"))
    if cands:
        return str(cands[0])
    return shutil.which("java")


def _rts_classes_dir() -> Path | None:
    cand = ROOT / ".build" / "jvm" / "rts"
    if cand.is_dir() and (cand / "ghcjvm").is_dir():
        return cand
    return None


W182_K_PROBE = """\
package ghcjvm.rts;

public final class W182KProbe {
  public static void main(String[] args) throws Exception {
    String mode = args[0];
    switch (mode) {
      case "fault" -> {
        int slots = Integer.parseInt(args[1]);
        int cap = Integer.parseInt(args[2]);
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, slots, false);
        int depth = 0;
        while (f.reserve(0, 1)) {
          f.pushR("w182");
          depth++;
          if (depth >= cap) {
            break;
          }
        }
        System.out.println("DEPTH=" + depth);
        System.out.println("FAULT=" + f.faultMessage());
        System.out.println("RAISED=" + (f.raised == null ? "null" : f.raised.getClass().getName()));
      }
      case "resolve" -> {
        try {
          System.out.println("RESOLVED=" + JarMain.resolveStackLimit());
        } catch (IllegalStateException e) {
          System.out.println("REFUSED=" + e.getMessage());
        }
      }
      case "packaged-refuse" -> {
        int slots = Integer.parseInt(args[1]);
        int status = Main.runPackaged(
            null, "w182-no-such.jar", null, "M", "pure", new String[0], slots);
        System.out.println("STATUS=" + status);
      }
      default -> {
        System.out.println("UNKNOWN-MODE=" + mode);
        System.exit(2);
      }
    }
  }
}
"""


class KFlagRegressionTest(unittest.TestCase):
    """Regression: the exact live-failure shapes now ride the -K lane."""

    def test_regression_t3677_bracket_maps_to_1024_slots(self):
        # 8k bytes // 8 = 1024 slots; the consumed bracket never
        # reaches the program (getArgs parity with the oracle).
        opts, rest = wrapper.translate_rts_args(["+RTS", "-K8k", "-RTS"])
        self.assertEqual(opts, ["-Dghcjvm.rts.stackLimit=1024"])
        self.assertEqual(rest, [])

    def test_regression_t3677_bracket_keeps_program_shape(self):
        opts, rest = wrapper.translate_rts_args(
            ["prog", "+RTS", "-K8k", "-RTS", "tail"])
        self.assertEqual(opts, ["-Dghcjvm.rts.stackLimit=1024"])
        self.assertEqual(rest, ["prog", "tail"])

    def test_regression_k_mixes_with_profiling_and_tuning_lanes(self):
        opts, rest = wrapper.translate_rts_args(
            ["+RTS", "-K8k", "-p", "-N2", "-G1", "-A32k", "-RTS"])
        self.assertEqual(opts, ["-Dghcjvm.rts.stackLimit=1024",
                               "-Dghcjvm.rts.prof=true"])
        self.assertEqual(rest, [])


class KFlagPositiveTest(unittest.TestCase):
    """Positive (+): the full -K grammar maps; the limit enforces live."""

    def test_positive_suffix_grammar_maps_to_slots(self):
        cases = {
            "-K8": 1, "-K64": 8, "-K7": 1, "-K1": 1,
            "-K1b": 1, "-K1B": 1, "-K8B": 1, "-K16": 2,
            "-K8k": 1024, "-K8K": 1024, "-K1m": 131072,
            "-K1M": 131072, "-K1g": 134217728, "-K1G": 134217728,
        }
        for flag, slots in cases.items():
            with self.subTest(flag=flag):
                opts, rest = wrapper.translate_rts_args(
                    ["+RTS", flag, "-RTS"])
                self.assertEqual((opts, rest),
                                 ([f"-Dghcjvm.rts.stackLimit={slots}"], []))

    def test_positive_shared_shapes_match_conformance_slots(self):
        # The packaged lane converts exactly like the unpackaged
        # --stack-limit lane on their shared grammar.
        if conformance_lib is None:
            self.skipTest("conformance_lib unavailable")
        for flag in ("-K8", "-K8k", "-K1m", "-K1M", "-K1g", "-K1G",
                     "-K64", "-K1024"):
            with self.subTest(flag=flag):
                opts, _ = wrapper.translate_rts_args(["+RTS", flag, "-RTS"])
                self.assertEqual(
                    opts,
                    [f"-Dghcjvm.rts.stackLimit="
                     f"{conformance_lib.k_flag_slots(flag)}"])

    def test_positive_markers_after_dashdash_pass_through(self):
        self.assertEqual(
            wrapper.translate_rts_args(["--", "+RTS", "-K8k", "-RTS"]),
            ([], ["--", "+RTS", "-K8k", "-RTS"]))

    @classmethod
    def _run_probe(cls, workdir: Path, java: str, rts: Path,
                   extra_java: list[str], *probe_args: str):
        # Compiled (not source-launched): the probe lives in package
        # ghcjvm.rts so it can touch the package-visible
        # JarMain/Main seams, and compilation puts it in the app
        # loader's runtime package instead of the source launcher's
        # memory loader (which would IllegalAccessError).
        javac = str(Path(java).parent / "javac")
        src = workdir / "ghcjvm" / "rts"
        src.mkdir(parents=True, exist_ok=True)
        probe = src / "W182KProbe.java"
        probe.write_text(W182_K_PROBE, encoding="utf-8")
        classes = workdir / "classes"
        classes.mkdir(parents=True, exist_ok=True)
        compiled = subprocess.run(
            [javac, "-cp", str(rts), "-d", str(classes), str(probe)],
            cwd=workdir, capture_output=True, text=True, timeout=300)
        if compiled.returncode != 0:
            raise AssertionError(
                f"probe compile failed: {compiled.stderr[-2000:]}")
        return subprocess.run(
            [java, *extra_java, "-cp",
             str(classes) + os.pathsep + str(rts),
             "ghcjvm.rts.W182KProbe", *probe_args],
            cwd=workdir, capture_output=True, text=True, timeout=300)

    def _live(self):
        java, rts = _find_java(), _rts_classes_dir()
        if java is None or rts is None:
            self.skipTest("live -K legs need Temurin 25 plus built RTS "
                          "classes (make rts-build-fast)")
        return java, rts

    def test_positive_small_limit_faults_cleanly_live(self):
        # The genuine enforcement seam packaged Haskell programs run
        # through: a 1024-slot fiber refuses deep pushing with a clean
        # stack-limit fault, never a host StackOverflowError.
        java, rts = self._live()
        with tempfile.TemporaryDirectory(prefix="w182-k-live-") as tmp:
            proc = self._run_probe(Path(tmp), java, rts, [], "fault",
                                   "1024", "1000000")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertIn("DEPTH=1024", proc.stdout)
        self.assertIn("FAULT=stack limit exceeded: 1024 slots per lane",
                      proc.stdout)
        self.assertIn("RAISED=ghcjvm.rts.HsException", proc.stdout)
        self.assertNotIn("StackOverflowError", proc.stderr)

    def test_positive_default_limit_absorbs_same_depth_live(self):
        java, rts = self._live()
        with tempfile.TemporaryDirectory(prefix="w182-k-live-") as tmp:
            proc = self._run_probe(Path(tmp), java, rts, [], "fault",
                                   "64000000", "200000")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertIn("DEPTH=200000", proc.stdout)
        self.assertIn("FAULT=null", proc.stdout)
        self.assertIn("RAISED=null", proc.stdout)

    def test_positive_resolve_defaults_and_reads_property_live(self):
        java, rts = self._live()
        with tempfile.TemporaryDirectory(prefix="w182-k-live-") as tmp:
            root = Path(tmp)
            proc = self._run_probe(root, java, rts, [], "resolve")
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            self.assertIn("RESOLVED=64000000", proc.stdout)
            proc = self._run_probe(root, java, rts,
                                   ["-Dghcjvm.rts.stackLimit=1024"],
                                   "resolve")
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            self.assertIn("RESOLVED=1024", proc.stdout)


class KFlagNegativeTest(unittest.TestCase):
    """Negative (-): malformed and unobservable controls fail closed."""

    def test_negative_malformed_k_refused(self):
        for args in (["+RTS", "-K", "-RTS"], ["+RTS", "-K0", "-RTS"],
                     ["+RTS", "-K-1", "-RTS"], ["+RTS", "-Kfoo", "-RTS"],
                     ["+RTS", "-K8w", "-RTS"], ["+RTS", "-K8W", "-RTS"],
                     ["+RTS", "-K8x", "-RTS"], ["+RTS", "-K1.5k", "-RTS"],
                     ["+RTS", "-K8kk", "-RTS"], ["+RTS", "-K", "8k", "-RTS"],
                     ["+RTS", "-K8k", "-K1m", "-RTS"],
                     ["+RTS", "-K1T", "-RTS"],
                     ["+RTS", "-K1000000T", "-RTS"]):
            with self.subTest(args=args):
                _refused_rts(list(args))

    def test_negative_unobservable_controls_still_refused(self):
        for args in (["+RTS", "-M10m", "-RTS"], ["+RTS", "-M1m", "-RTS"],
                     ["+RTS", "-t", "-RTS"], ["+RTS", "-s", "-RTS"],
                     ["+RTS", "-S", "-RTS"], ["+RTS", "-T", "-RTS"],
                     ["+RTS", "-C", "-RTS"], ["+RTS", "-C30", "-RTS"],
                     ["+RTS", "-k8", "-RTS"], ["+RTS", "-N4", "-RTS"],
                     ["+RTS", "-N1", "-RTS"], ["+RTS", "-H", "-RTS"],
                     ["+RTS", "-c", "-RTS"], ["+RTS", "-K8k", "-RTS", "-RTS"],
                     ["+RTS", "-K8k"], ["-RTS"]):
            with self.subTest(args=args):
                _refused_rts(list(args))

    def test_negative_ghcrts_still_refused(self):
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments(["+RTS", "-K8k", "-RTS"],
                                    {"GHCRTS": "-K8k"})

    def test_negative_bad_property_and_limit_refuse_live(self):
        java, rts = _find_java(), _rts_classes_dir()
        if java is None or rts is None:
            self.skipTest("live -K legs need Temurin 25 plus built RTS "
                          "classes (make rts-build-fast)")
        with tempfile.TemporaryDirectory(prefix="w182-k-live-") as tmp:
            root = Path(tmp)
            for raw in ("0", "-5", "abc", "12x", "2147483648", "8k"):
                with self.subTest(raw=raw):
                    proc = KFlagPositiveTest._run_probe(
                        root, java, rts,
                        [f"-Dghcjvm.rts.stackLimit={raw}"], "resolve")
                    self.assertEqual(proc.returncode, 0,
                                     proc.stderr[-2000:])
                    self.assertIn("REFUSED=", proc.stdout)
            for slots in ("0", "-7"):
                with self.subTest(slots=slots):
                    proc = KFlagPositiveTest._run_probe(
                        root, java, rts, [], "packaged-refuse", slots)
                    self.assertEqual(proc.returncode, 0,
                                     proc.stderr[-2000:])
                    self.assertIn("STATUS=5", proc.stdout)
                    self.assertIn("stack limit must be positive",
                                  proc.stderr)


if __name__ == "__main__":
    unittest.main()
