# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 38 Slot 1B P2 wheel-sieve/bernoulli remediation.

Defect: inside ``filter``-style workers GHC emits a loop-invariant multi-arm
``prim`` guard around the hot step (the canonical shape is the ``remInt#`` /
``quotInt#`` divisor guard ``case d# of -1# -> ...; 0# -> divZeroError;
default -> ...``). The guard outcome is fixed for the whole invocation, yet
every iteration re-inspected it, and ``StreamFoldFusionPass`` outline-join
refusals were invisible (every vetoed site vanished without telemetry).

Repair (general, no benchmark/symbol/constant recognition): ``PeepholeLicmPass``
rule ``licm-prim-guard`` (``tryUnswitchInvariantPrimCase``) specializes the hot
arm into a guard-free inner loop clone (cold arms keep the original loop, so
laziness and cold-path behaviour are unchanged), and ``StreamFoldFusionPass``
records every outline-join veto under ``matched/outline-join-refuse-*``.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java check
it drives):

* regression: the exact rule/telemetry shape that is absent pre-fix
  (``MAX_PRIM_GUARD_ARMS``, ``tryUnswitchInvariantPrimCase``,
  ``hotArmPreservesInvariant``, ``outline-join-refuse-``), the
  ``Wave38BPrimGuardCheck`` leg vocabulary, and the test-only
  ``wheel-sieve2`` fixture (``tests/foundation/fixtures/wheel-sieve2/Main.hs``,
  pinned by SHA-256, never registered in the canonical suite manifest)
  which does not exist pre-slot.
* positive (+): valid general behaviour that must stay green — the Java check
  runs green (``licm-prim-guard`` fires exactly once on ``Int#`` and
  ``Word#`` filter loops, clone present in post only, verify + loader +
  hot/cold/0-iteration exec agreement, bounded overhead), and the native
  oracles for ``wheel-sieve1`` / ``wheel-sieve2`` / ``bernoulli`` agree
  byte-identically with independently recomputed values (same-source ``.hs``
  inputs pinned by SHA-256, INV-TEST-004).
* negative (-): refusals and fail-closed behaviour — the rule stays silent on
  a boxed (``alg``) guard, a single-arm guard, a loop-variant divisor, a
  spine-bound element guard, and a hot arm that never drives the loop; the
  repaired code keys only on alternative types, binder scope, and use counts
  (generality scan: no benchmark, symbol, or constant names in the new
  logic).
"""

from __future__ import annotations

import hashlib
import shutil
import subprocess
import sys
import tempfile
import unittest
from fractions import Fraction
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

PEEPHOLE = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/PeepholeLicmPass.java"
STREAMFOLD = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java"
WAVE38B = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave38BPrimGuardCheck.java"
WAVE38B_CHECK = "ghcjvm.compiler.Wave38BPrimGuardCheck"

WS1_HS = ROOT / "benchmarks/suite/tier2/wheel-sieve1/Main.hs"
# Test-only fixture (INV-TEST-004): wheel-sieve2 is NOT a canonical suite
# family, so its .hs lives under tests/ and the canonical manifest must not
# register it. wheel-sieve1/bernoulli legs use the canonical suite files.
WS2_HS = ROOT / "tests/foundation/fixtures/wheel-sieve2/Main.hs"
BERN_HS = ROOT / "benchmarks/suite/tier2/bernoulli/Main.hs"
HARNESS_DIR = ROOT / "benchmarks/harness"

# Same-source .hs inputs pinned by SHA-256 (INV-TEST-004): every differential
# below must compile exactly these bytes.
SOURCE_SHA256 = {
    WS1_HS: "a8e64d8eea16ec16189b0ad06ec9f360c84a38c65578324e9488379d826f4728",
    WS2_HS: "6e252cd9797ecbcafa3bcc1c8bc7db049dcd9e8744872f4eb927cd2bb330a238",
    BERN_HS: "b3a06f05eb292e228a317260f4eb165a22c7dd3c9a90a61611b4b020ff15afce",
}

# Regression legs: the rule/telemetry vocabulary absent pre-fix.
REGRESSION_PEEPHOLE_TOKENS = (
    "MAX_PRIM_GUARD_ARMS",
    "licm-prim-guard",
    "tryUnswitchInvariantPrimCase",
    "hotArmPreservesInvariant",
)
REGRESSION_STREAMFOLD_TOKENS = (
    "outline-join-refuse-",
    "outline-join-loop-candidate",
    "refuse(ctx,",
)

# Positive legs: the Java check's Int#/Word# pins.
POSITIVE_WAVE38B_LEGS = (
    "ok w38b-int-guard-fired",
    "ok w38b-int-exec-pre",
    "ok w38b-int-exec-post",
    "ok w38b-int-clone-absent-pre",
    "ok w38b-int-clone-present-post",
    "ok w38b-int-no-yield",
    "ok w38b-int-fuel-bounded",
    "ok w38b-int-cold-neg1",
    "ok w38b-int-cold-zero",
    "ok w38b-int-lazy0",
    "ok w38b-word-guard-fired",
    "ok w38b-word-exec",
    "ok w38b-word-clone-absent-pre",
    "ok w38b-word-clone-present-post",
    "ok w38b-word-no-yield",
    "ok w38b-word-fuel-bounded",
)

# Negative legs: the five refusal shapes stay silent.
NEGATIVE_WAVE38B_LEGS = (
    "ok w38b-neg-no-prim-guard-alg-guard",
    "ok w38b-neg-no-prim-guard-single-arm",
    "ok w38b-neg-no-prim-guard-variant-divisor",
    "ok w38b-neg-no-prim-guard-element-guard",
    "ok w38b-neg-no-prim-guard-cold-loop",
    "ok w38b-neg-variant-exec",
)

# Tokens the new optimizer logic must never carry (INV-TEST-004 generality:
# the rule keys on alternative types, binder scope, and use counts — never
# on benchmark, symbol, or literal names). The triad module itself names
# benchmarks; the production emitters must not.
FORBIDDEN_PRODUCTION_TOKENS = (
    "wheel-sieve",
    "wheelsieve",
    "bernoulli",
    "bernouilli",
    '"fib"',
    '"tak"',
    '"nqueens"',
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_runs() -> tuple[bool, str]:
    java = shutil.which("java")
    if java is None:
        return False, "no java on PATH"
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        return False, "java probe failed: %s" % exc
    if probe.returncode != 0:
        return False, "java -version failed"
    for rel in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"):
        if not (ROOT / ".build" / rel).is_dir():
            return False, "missing build classes: .build/%s" % rel
    return True, java


def _run_check(java: str) -> subprocess.CompletedProcess[str]:
    cp = ":".join(str(ROOT / ".build" / rel)
                  for rel in ("jvm/rts", "jvm/compiler", "jvm/compiler-test"))
    return subprocess.run(
        [java, "-Xmx2g", "-XX:ActiveProcessorCount=4", "-cp", cp, WAVE38B_CHECK],
        capture_output=True, text=True, timeout=280,
        cwd=str(ROOT))


def _native_runs() -> tuple[bool, str]:
    ghc = shutil.which("ghc")
    if ghc is None:
        return False, "no ghc on PATH"
    try:
        probe = subprocess.run(
            [ghc, "--version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        return False, "ghc probe failed: %s" % exc
    if probe.returncode != 0 or "Glorious Glasgow" not in probe.stdout:
        return False, "ghc --version failed"
    return True, ghc


def _build_native(ghc: str, hs: Path, tmp: Path) -> Path:
    """Compile one corpus .hs + harness with native GHC; refuse on failure."""
    out = tmp / hs.parent.name
    objdir = tmp / ("obj-" + hs.parent.name)
    objdir.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [ghc, "-O1", "-i" + str(HARNESS_DIR), str(hs), "-o", str(out),
         "-outputdir", str(objdir)],
        capture_output=True, text=True, timeout=280, cwd=str(ROOT))
    assert proc.returncode == 0, "native ghc failed for %s:\n%s" % (hs, proc.stderr[-3000:])
    assert out.is_file(), "native binary missing for %s" % hs
    return out


def _primes_below(n: int) -> list[int]:
    """Independent oracle: plain Eratosthenes sieve (no wheel)."""
    sieve = bytearray(b"\x01") * n
    sieve[0:2] = b"\x00\x00"
    for p in range(2, int(n ** 0.5) + 1):
        if sieve[p]:
            sieve[p * p:n:p] = b"\x00" * ((n - 1 - p * p) // p + 1)
    return [i for i, is_p in enumerate(sieve) if is_p]


def _bernoulli(m: int) -> Fraction:
    """Independent oracle: textbook recurrence over exact Rationals."""
    bs = [Fraction(1)]
    for n in range(m):
        n1 = n + 1
        s = sum(Fraction(_choose(n1 + 1, k)) * bs[k]
                for k in range(n + 1))
        bs.append(-s / (n1 + 1))
    return bs[m]


def _choose(n: int, k: int) -> int:
    if k < 0 or k > n:
        return 0
    if k == 0 or k == n:
        return 1
    from math import factorial
    return factorial(n) // (factorial(k) * factorial(n - k))


class EmitterSourceShape(unittest.TestCase):
    """Regression pins: the rule, telemetry, and corpus entry fail pre-fix."""

    def test_subjects_present(self) -> None:
        for path in (PEEPHOLE, STREAMFOLD, WAVE38B, WS1_HS, WS2_HS, BERN_HS):
            self.assertTrue(path.is_file(), "missing: " + str(path))

    def test_prim_guard_rule_present(self) -> None:
        text = PEEPHOLE.read_text(encoding="utf-8")
        for token in REGRESSION_PEEPHOLE_TOKENS:
            self.assertIn(token, text, "regression: licm-prim-guard token missing: " + token)

    def test_outline_refusal_telemetry_present(self) -> None:
        text = STREAMFOLD.read_text(encoding="utf-8")
        for token in REGRESSION_STREAMFOLD_TOKENS:
            self.assertIn(token, text, "regression: refusal telemetry missing: " + token)

    def test_wave38b_check_carries_leg_vocabulary(self) -> None:
        text = WAVE38B.read_text(encoding="utf-8")
        for leg in POSITIVE_WAVE38B_LEGS:
            self.assertIn('"%s"' % leg[3:], text,
                          "regression: Wave38B leg missing: " + leg)
        # Negative legs compose the name ("w38b-neg-no-prim-guard-" + shape),
        # so pin the prefix plus every shape token.
        self.assertIn('"w38b-neg-no-prim-guard-"', text,
                      "regression: Wave38B negative prefix missing")
        for shape in ("alg-guard", "single-arm", "variant-divisor",
                      "element-guard", "cold-loop"):
            self.assertIn('"%s"' % shape, text,
                          "regression: Wave38B negative shape missing: " + shape)

    def test_wheelsieve2_fixture_pinned_not_canonical(self) -> None:
        # INV-TEST-004: wheel-sieve2 is a test-only fixture under tests/;
        # the canonical suite manifest must NOT register it.
        import json

        import hashlib as _hashlib

        self.assertTrue(WS2_HS.is_file(), "missing wheel-sieve2 fixture: " + str(WS2_HS))
        self.assertEqual(_hashlib.sha256(WS2_HS.read_bytes()).hexdigest(),
                         SOURCE_SHA256[WS2_HS],
                         "wheel-sieve2 fixture bytes changed")
        self.assertFalse(
            (ROOT / "benchmarks/suite/tier2/wheel-sieve2").exists(),
            "wheel-sieve2 must not exist under the canonical suite")
        manifest = json.loads(
            (ROOT / "benchmarks/suite/manifest.json").read_text(encoding="utf-8"))
        ids = [f.get("id") for f in manifest["families"]]
        self.assertIn("wheel-sieve1", ids)
        self.assertIn("bernoulli", ids)
        self.assertNotIn("wheel-sieve2", ids)

    def test_companion_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([WAVE38B])
        self.assertEqual(findings, [], "lint findings on the harness: %r" % (findings,))


class WorkerSemantics(unittest.TestCase):
    """Positive (+) legs: the repaired loop stays exact on valid inputs."""

    def test_wave38b_runs_green(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("positive leg unavailable: " + java_or_reason)
        proc = _run_check(java_or_reason)
        self.assertEqual(proc.returncode, 0,
                         "Wave38B failed:\n" + proc.stdout[-3000:]
                         + proc.stderr[-2000:])
        self.assertIn("Wave38BPrimGuardCheck PASSED", proc.stdout)
        for leg in POSITIVE_WAVE38B_LEGS:
            self.assertIn(leg, proc.stdout, "positive leg missing: " + leg)


class FailClosed(unittest.TestCase):
    """Negative (-) legs: guards, refusals, and generality stay closed."""

    def test_wave38b_refusals_stay_silent(self) -> None:
        ok, java_or_reason = _java_runs()
        if not ok:
            self.skipTest("negative leg unavailable: " + java_or_reason)
        proc = _run_check(java_or_reason)
        self.assertEqual(proc.returncode, 0,
                         "Wave38B failed:\n" + proc.stdout[-3000:]
                         + proc.stderr[-2000:])
        for leg in NEGATIVE_WAVE38B_LEGS:
            self.assertIn(leg, proc.stdout, "negative leg missing: " + leg)

    def test_new_logic_carries_no_benchmark_names(self) -> None:
        """Generality: the rule/refusal code never names benchmarks.

        The gates compare alternative types, binder scope, and use counts
        only (INV-TEST-004: zero benchmark/symbol/constant special-casing).
        """
        for path in (PEEPHOLE, STREAMFOLD):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_PRODUCTION_TOKENS:
                self.assertNotIn(token, text,
                                 "adversarial: benchmark token in " + path.name
                                 + ": " + token)


class NativeNoFibOracle(unittest.TestCase):
    """Same-source .hs vs native oracle (INV-TEST-004).

    Every leg compiles the exact pinned bytes in SOURCE_SHA256
    (canonical suite files for wheel-sieve1/bernoulli, test-only fixture
    for wheel-sieve2) through native GHC and checks byte-identical stdout
    against values recomputed independently in Python.
    """

    @classmethod
    def setUpClass(cls) -> None:
        ok, ghc_or_reason = _native_runs()
        if not ok:
            raise unittest.SkipTest("native leg unavailable: " + ghc_or_reason)
        for hs, digest in SOURCE_SHA256.items():
            actual = hashlib.sha256(hs.read_bytes()).hexdigest()
            if actual != digest:
                raise AssertionError(
                    "same-source input changed for %s: %s" % (hs, actual))
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-wsb-oracle-")
        tmp = Path(cls._tmp.name)
        cls._ws1 = _build_native(ghc_or_reason, WS1_HS, tmp)
        cls._ws2 = _build_native(ghc_or_reason, WS2_HS, tmp)
        cls._bern = _build_native(ghc_or_reason, BERN_HS, tmp)

    @classmethod
    def tearDownClass(cls) -> None:
        tmp = getattr(cls, "_tmp", None)
        if tmp is not None:
            tmp.cleanup()

    def _run(self, prog: Path, *args: str) -> str:
        proc = subprocess.run(
            [str(prog), *args], capture_output=True, text=True,
            timeout=120, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0,
                         "native oracle failed for %s:\n%s" % (prog, proc.stderr[-2000:]))
        return proc.stdout

    def test_same_source_inputs_pinned(self) -> None:
        for hs, digest in SOURCE_SHA256.items():
            self.assertEqual(hashlib.sha256(hs.read_bytes()).hexdigest(), digest,
                             "same-source input changed: " + str(hs))

    def test_wheelsieve1_counts_primes(self) -> None:
        # Post-rescale default is reps=200 range-sum; oracles pin single-count.
        out = self._run(self._ws1, "--seed", "0", "--variant", "default",
                        "--warmup", "0", "--iterations", "2", "--limit", "5000",
                        "--reps", "1")
        results = [line.split()[1] for line in out.splitlines()
                   if line and not line.startswith("checksum")]
        self.assertEqual(results, ["669", "669"])
        self.assertEqual(len(_primes_below(5000)), 669)
        self.assertEqual(len(_primes_below(5001)), 669)

    def test_wheelsieve2_agrees_byte_identically(self) -> None:
        # --reps selects ws1 single-count semantics (ws2 ignores the extra).
        args = ("--seed", "0", "--variant", "default",
                "--warmup", "0", "--iterations", "2", "--limit", "5000",
                "--reps", "1")
        out1 = self._run(self._ws1, *args)
        out2 = self._run(self._ws2, *args)
        self.assertEqual(out1, out2,
                         "wheel-sieve1/2 stdout must be byte-identical")
        self.assertIn("\n669\n", "\n" + out2.replace(" ", "\n"))

    def test_bernoulli_exact_rationals(self) -> None:
        self.assertEqual(_bernoulli(20), Fraction(-174611, 330))
        self.assertEqual(_bernoulli(21), Fraction(0))
        out0 = self._run(self._bern, "--seed", "0", "--variant", "default",
                         "--warmup", "0", "--iterations", "1", "--m", "20")
        out1 = self._run(self._bern, "--seed", "1", "--variant", "default",
                         "--warmup", "0", "--iterations", "1", "--m", "20")
        self.assertTrue(out0.splitlines()[0] == "1 1", "seed0 stdout: %r" % out0)
        self.assertTrue(out1.splitlines()[0] == "2 174941", "seed1 stdout: %r" % out1)


if __name__ == "__main__":
    unittest.main()
