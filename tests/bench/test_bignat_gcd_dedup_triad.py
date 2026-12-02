# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane rts-gcd-dedup (single-copy GCD repair).

The ``integerGcd`` path paid two allocations per operand: one
``magLimbsCons`` copy plus one ``Arrays.copyOf`` working pair inside
``gcdLimbsPure``. The repair adds a caller-owned leg (``gcdLimbsOwned``)
that reduces the allocation-side arrays in place through one shared
in-place core (``gcdReduceInPlace``), while the borrowed leg
(``gcdLimbsPure``) keeps its non-mutating contract for inputs that are
read after the GCD (LCM exact division/multiply, the rational
normalizer, over-long staged limbs). Zero benchmark, symbol, or constant
special-casing (INV-QUAL-006): the change is structural for every
operand shape at or below the general ``GCD_LIMB_CAP`` limb window.

INV-QUAL-007 triad mapping (all legs live in this module plus the RTS
check it builds and runs):

* regression: the exact new shapes absent pre-fix (owned-leg, shared-core,
  and call-site pins that fail on the pre-fix tree) plus the live
  ``GcdDedupCheck`` owned-vs-borrowed-vs-oracle agreement that cannot
  even link pre-fix (the owned entry point is new).
* positive (+): valid general behaviour that must stay green — the live
  JVM ``GcdDedupCheck`` differential (owned/borrowed ``gcd``,
  ``integerGcd``/``naturalGcd``/``bigNatGcd``/``integerLcm``/
  ``naturalLcm`` over signs, zeros, 1-33 limb magnitudes, and wide
  fallback shapes against the ``BigInteger`` oracle), plus the existing
  ``SliceHBigNatCheck`` and ``NofibBignatLimbsCheck`` oracle suites.
* negative (-): refusals and fail-closed behaviour — over-cap shapes
  decline the pure legs (``null``, no throw, no hang) while the public
  entries answer via the fallback; ``gcd(0, 0)`` stays total; the owned
  body carries zero second-copy allocations by construction (static
  check); and no benchmark name, symbol, or constant appears in any new
  code (INV-QUAL-006).

No timing assertions: this lane pins the mechanism (one allocation-side
copy, in-place reduction, preserved contracts), not wall-clock ratios.
This module never skips: an unavailable JVM leg fails loudly instead of
passing vacuously.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BIGNAT = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/GcdDedupCheck.java"

# Regression pins: new lane shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (BIGNAT, "static long[] gcdLimbsOwned(long[] a, int an, long[] b, int bn)"),
    (BIGNAT, "private static long[] gcdReduceInPlace(long[] u, int ulen, long[] v, int vlen)"),
    (BIGNAT, "return gcdReduceInPlace(a, an, b, bn);"),
    (
        BIGNAT,
        "return gcdReduceInPlace(Arrays.copyOf(a, an), an, Arrays.copyOf(b, bn), bn);",
    ),
    (BIGNAT, "long[] g = gcdLimbsOwned(ma, ma.length, mb, mb.length);"),
    (BIGNAT, "Lane rts-gcd-dedup"),
    (CHECK, "regression-owned-pure-agree-"),
    (CHECK, "regression-pure-immutable-a-"),
    (CHECK, "regression-owned-zero-identity"),
    (CHECK, "regression-owned-consumed"),
    (CHECK, "neg-pure-overcap-null"),
    (CHECK, "GcdDedupCheck: "),
)

# Borrowed-leg contract pins: these must stay exactly as specified.
PURE_CONTRACT_PINS = (
    (BIGNAT, "inputs are borrowed and never mutated"),
    (BIGNAT, "Callers holding"),
    (BIGNAT, "freshly allocated exact-length magnitudes"),
)

# New-logic regions that must carry zero benchmark tokens (INV-QUAL-006).
FORBIDDEN_TOKENS = (
    "bignum-arith-show",
    "bernoulli",
    "integer-divmod",
    "wheel-sieve",
    "pidigits",
    "sentinel",
    "t22671",
    "showKernel",
)
MARKER = "Lane rts-gcd-dedup"
MARKER_WINDOW_BEFORE = 8
MARKER_WINDOW_AFTER = 40


def _marker_regions(path: Path) -> list[str]:
    lines = path.read_text(encoding="utf-8").splitlines()
    regions: list[str] = []
    for i, line in enumerate(lines):
        if MARKER in line:
            lo = max(0, i - MARKER_WINDOW_BEFORE)
            hi = min(len(lines), i + MARKER_WINDOW_AFTER + 1)
            regions.append("\n".join(lines[lo:hi]))
    return regions


def _method_body(path: Path, signature: str) -> str:
    """Extract the body of a 2-space-indented Java method by signature."""
    lines = path.read_text(encoding="utf-8").splitlines()
    start = next(i for i, line in enumerate(lines) if signature in line)
    end = next(
        i for i in range(start + 1, len(lines)) if lines[i] == "  }"
    )
    return "\n".join(lines[start : end + 1])


def _java_or_fail() -> str:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        raise AssertionError("live JVM leg unavailable: no java/javac on PATH")
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60
        )
    except Exception as exc:  # noqa: BLE001
        raise AssertionError(f"live JVM leg unavailable: java probe failed: {exc}")
    if probe.returncode != 0:
        raise AssertionError("live JVM leg unavailable: java -version failed")
    return java


def _build_modules() -> None:
    import os

    env = dict(os.environ)
    out_rts = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "rts"],
        capture_output=True,
        text=True,
        timeout=600,
        cwd=str(ROOT),
        env=env,
    )
    if out_rts.returncode != 0:
        raise AssertionError(
            "rts build failed:\n" + out_rts.stdout[-4000:] + out_rts.stderr[-4000:]
        )
    out_test = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "rts-test"],
        capture_output=True,
        text=True,
        timeout=600,
        cwd=str(ROOT),
        env=env,
    )
    if out_test.returncode != 0:
        raise AssertionError(
            "rts-test build failed:\n" + out_test.stdout[-4000:] + out_test.stderr[-4000:]
        )


def _run_java_class(java: str, classpath: str, main: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [java, "-Xmx4g", "-cp", classpath, main],
        capture_output=True,
        text=True,
        timeout=600,
        cwd=str(ROOT),
    )


class GcdDedupRegressionPinsTests(unittest.TestCase):
    """Regression: lane source pins absent pre-fix."""

    def test_source_pins_present(self) -> None:
        for path, token in REGRESSION_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertTrue(path.is_file(), f"missing owned file {path}")
                self.assertIn(
                    token,
                    path.read_text(encoding="utf-8"),
                    f"regression pin missing: {token}",
                )

    def test_pure_contract_pins_present(self) -> None:
        for path, token in PURE_CONTRACT_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertIn(
                    token,
                    path.read_text(encoding="utf-8"),
                    f"borrowed-leg contract pin missing: {token}",
                )


class GcdDedupGeneralityTests(unittest.TestCase):
    """Negative: zero second copy in the owned leg; zero benchmark tokens."""

    def test_owned_leg_has_no_second_copy(self) -> None:
        body = _method_body(BIGNAT, "static long[] gcdLimbsOwned(long[] a, int an")
        self.assertNotIn(
            "Arrays.copyOf",
            body,
            "owned leg must reduce the caller's arrays in place (no copyOf)",
        )
        self.assertIn(
            "return gcdReduceInPlace(a, an, b, bn);",
            body,
            "owned leg must feed its own arrays into the shared core",
        )

    def test_pure_leg_keeps_single_working_copy(self) -> None:
        body = _method_body(BIGNAT, "static long[] gcdLimbsPure(long[] a, int an")
        self.assertIn(
            "Arrays.copyOf(a, an)",
            body,
            "borrowed leg must still copy side a (non-mutating contract)",
        )
        self.assertIn(
            "Arrays.copyOf(b, bn)",
            body,
            "borrowed leg must still copy side b (non-mutating contract)",
        )
        self.assertIn(
            "gcdReduceInPlace(",
            body,
            "borrowed leg must share the in-place core",
        )

    def test_borrowed_leg_retained_where_inputs_are_reused(self) -> None:
        text = BIGNAT.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("gcdLimbsPure(ma, ma.length, mb, mb.length)"),
            2,
            "LCM legs must keep the borrowed leg (magnitudes reused below)",
        )
        self.assertIn(
            "gcdLimbsPure(mn, ne, md, de)",
            text,
            "rational normalizer must keep the borrowed leg",
        )

    def test_no_benchmark_tokens_in_new_regions(self) -> None:
        regions = _marker_regions(BIGNAT)
        self.assertTrue(regions, "no lane regions found in BigNatOps.java")
        for token in FORBIDDEN_TOKENS:
            with self.subTest(path="BigNatOps.java", token=token):
                hits = [r for r in regions if token in r]
                self.assertEqual(
                    hits, [], f"benchmark token {token!r} in lane region"
                )

    def test_no_benchmark_tokens_in_check(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        for token in FORBIDDEN_TOKENS:
            with self.subTest(token=token):
                self.assertNotIn(
                    token, text, f"benchmark token {token!r} in {CHECK.name}"
                )


class GcdDedupLiveCheckTests(unittest.TestCase):
    """Positive (+) and negative (-) live JVM legs; never skips."""

    _built = False

    @classmethod
    def _ensure_built(cls) -> None:
        if not cls._built:
            _build_modules()
            cls._built = True

    def _run_check(self, java: str, main: str, summary: re.Pattern[str]) -> int:
        run = _run_java_class(
            java,
            str(ROOT / ".build" / "jvm" / "rts-test")
            + ":" + str(ROOT / ".build" / "jvm" / "rts"),
            main,
        )
        self.assertEqual(run.returncode, 0, f"{main} failed:\n" + run.stdout[-4000:])
        match = summary.search(run.stdout)
        self.assertIsNotNone(match, f"summary line missing:\n" + run.stdout[-2000:])
        count = int(match.group(1))  # type: ignore[union-attr]
        self.assertGreater(count, 0, f"zero checks ran in {main}")
        return count

    def test_gcd_dedup_check_passes(self) -> None:
        java = _java_or_fail()
        self._ensure_built()
        self._run_check(
            java,
            "ghcjvm.rts.GcdDedupCheck",
            re.compile(r"GcdDedupCheck: (\d+) checks passed"),
        )

    def test_slice_h_bignat_check_passes(self) -> None:
        java = _java_or_fail()
        self._ensure_built()
        self._run_check(
            java,
            "ghcjvm.rts.SliceHBigNatCheck",
            re.compile(r"SliceHBigNatCheck: (\d+) checks passed"),
        )

    def test_nofib_bignat_limbs_check_passes(self) -> None:
        java = _java_or_fail()
        self._ensure_built()
        self._run_check(
            java,
            "ghcjvm.rts.NofibBignatLimbsCheck",
            re.compile(r"PASS (\d+) checks"),
        )


if __name__ == "__main__":
    unittest.main()

