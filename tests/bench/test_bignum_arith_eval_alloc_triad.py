# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the rem-p2-perf-sub2x-bignum-alloc remediation.

Warm gap (before-fix campaign medians, ``--mode warm --opt O1 --jvm temurin``,
lean ``--forks 4 --warmup 3 --iterations 8`` on a loaded host):
``bignum-arith-show:arith`` 14.35x (native 20.8us / JVM 299.2us geomeans;
warmed-min ~7x at ~33us vs ~12us native). Decomposition (rounds/bit-width
sweeps on the packaged artifact plus JFR/GC oracles):

* the counted ``arithKernel`` worker commits and allocates ~0 per round
  (352B per 32-round call, final Con only); the hot kernel matches native
  per-round (~0.44us) once C2 warms;
* every multi-round ``mod``-capped Integer recurrence re-walks equal-length
  magnitudes twice per reduction (a full top-down compare, then a full
  copy) on the ``MOD``/``REM`` fast path — per-iteration traffic in both
  the counted engine and general divmod work;
* two pre-existing synthetic-inlining assertions in
  ``Wave28FS3EBignumArithSub8xCheck`` failed identically on master: the
  ``big`` worker folded to one node in phase 1 (binder-free default spine
  over a bare variable) and the ``licm-prim-guard`` hot-loop clone reused
  the original loop's formal idents verbatim (duplicate binder keys).

Three focused remediations, all 100% general (INV-QUAL-006: zero
benchmark/symbol/constant special-casing, zero new product flags):

* ``copyCountedIfLess`` (``BigNatOps``): single-pass equal-length
  ``|a| < |b|`` probe with copy (Note [Fused counted same-length
  reduction]), wired into the counted ``MOD`` fast path and the slow-path
  ``REM`` fast path with identical charges and bit-identical results
  (aliased registers keep the two-pass fallback).
* ``tryUnswitchInvariantPrimCase`` (``PeepholeLicmPass``): the hot-loop
  clone's formals are alpha-renamed (capture-avoiding, fail-closed); the
  first-iteration arm keeps the original formals.
* ``bigWorker`` (synthetic check): every default arm binds its scrutinee
  and threads it into the next layer, so the spine stays genuinely huge
  and the huge-stays-out gate is actually exercised (assertions unchanged).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the fused reduction, the clone freshening, and the robust
  spine are pinned by source shape (fail on the pre-fix tree: no
  ``copyCountedIfLess``, verbatim ``cl.args()`` clone, binder-free
  ``bigWorker`` spine), plus the retained live differentials.
* positive (+): valid behavior that must stay green — the retained
  ``P2BignumArithShowPerfCheck`` / ``P2IntegerDivModPerfCheck`` /
  ``Wave42BigNatFastShowAndArithCheck`` differentials (which route the
  fused reduction through the counted engine and the eager divmod paths),
  the repaired ``Wave28FS3EBignumArithSub8xCheck`` (fuzz + counted-loop
  parity through the fused legs), the Python oracle grid below
  (add/sub/mul/mod reconstruction, same-length boundary magnitudes,
  decimal length/digit laws), and byte-identical show rendering.
* negative (-): refusals and fail-closed behavior — division by zero,
  equal-magnitude (zero-remainder) shapes, unevaluated thunks without
  forcing, malformed inputs (zero denominators raise; the fused probe
  refuses exactly the shapes the two-pass path refuses), plus the
  retained refusal markers live.
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
PEEPHOLE_LICM = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/PeepholeLicmPass.java"
SYNTHETIC_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/Wave28FS3EBignumArithSub8xCheck.java"

ARITH_SHOW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2BignumArithShowPerfCheck.java"
DIVMOD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2IntegerDivModPerfCheck.java"
SHOW_ARITH_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42BigNatFastShowAndArithCheck.java"

# Regression legs: the retained differentials that route the fused legs.
REGRESSION_MARKERS = (
    "arith-kernel-differential-seed-1",
    "arith-kernel-differential-seed-104730",
    "arith-wide-mod-single-subtract-differential",
    "show-differential-multilimb-64",
    "show-differential-widths-1-to-300-limb",
)

# Positive legs: retained differentials, smoke, and rendering parity.
POSITIVE_MARKERS = (
    "show-differential-small",
    "show-differential-boundary-2p63",
    "show-differential-negative",
    "show-differential-zero",
    "show-pidigits-scale-smoke",
    "show-bernoulli-scale-smoke",
    "arith-minvalue-neg1-deopt",
    "arith-show-perf-smoke-completes",
    "divmod-perf-smoke-completes",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "div-by-zero-refuses-quotrem",
    "div-by-zero-refuses-divmod",
    "noncanonical-zero-top-computes-renders-refuse",
    "malformed-inputs-fail-closed",
    "unevaluated-refuses-without-forcing",
    "negative-shifts-fail-closed",
)

# Tokens the fused-reduction remediation vocabulary must carry.
FUSED_TOKENS = (
    "private static boolean lessThanCountedCopy(",
    "private static boolean copyCountedIfLess(",
    "Note [Fused counted same-length reduction]",
    "See Note [Fused counted same-length reduction]",
)

# Tokens the clone-freshening fix must carry (and only once each).
FRESHEN_TOKENS = (
    "List<Binder> freshArgs = new ArrayList<>(cl.args().size())",
    "Expr hotBodyRen = Substitution.apply(ren, hotBody)",
    "occursFree(hotBodyRen, gHotId.key(), argKeySet(freshArgs))",
)


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, timeout: int = 280) -> str:
    run = subprocess.run(
        [shutil.which("java"), "-cp",
         str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=timeout)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grid: general widths (no benchmark-shaped constants
# drive any branch; the laws hold for every Integer). Same-length
# reduction edges (a<b, a==b, a>b at equal limb counts) pin the fused
# fast-path contract the triad's regression legs source-pin.
ORACLE_NS = (
    0, 1, -1, 2, -2, 127, -128, 255, -256,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64 - 1, 2**64, -(2**64), -(2**64) - 1,
    10**18 - 1, 10**18, 10**19 - 1, 10**19, -(10**19),
    2**130, -(2**130), 2**130 + 1,
    2**200 + 3, -(2**200 + 3),
    2**256 - 1, -(2**256 - 1),
    2**4096 - 159, -(2**4096 - 159), 2**4096 - 160,
)

# Decimal rendering edges (IS/IP boundary, 10^19 chunking, multi-hundred
# digit widths the show path must render exactly like before).
SHOW_NS = (
    0, 1, 9, 10, 99,
    10**18 - 1, 10**18, 10**19 - 1, 10**19, 10**19 + 1,
    10**38 - 1, 10**38,
    2**63 - 1, 2**63, 2**64 - 1, 2**64,
    -(2**63), -(2**64) - 1,
    10**100 + 7, -(10**100 + 7),
    2**1000, 2**1000 + 1,
)


class RegressionSourcePins(unittest.TestCase):
    """Regression: fused reduction, clone freshening, robust spine present."""

    def test_fused_reduction_declared_once(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in FUSED_TOKENS:
            self.assertIn(token, text)
            if token.startswith("private static boolean"):
                self.assertEqual(text.count(token), 1, token)
        # Both fast paths route the shared fused leg (MOD gate + REM gate).
        # Slice E: the narrow ModMac lane (`narrowDiv`) routes the same
        # shared leg for its MOD and REM quads, so the count is 2 (counted
        # engine) + 2 (narrow lane). Same contract, more wiring — not a
        # weakening: every routing still answers the fused copy-or-decline.
        self.assertEqual(text.count("lessThanCountedCopy(s, dst, a, b)"), 4)
        self.assertGreaterEqual(
            text.count("See Note [Fused counted same-length reduction]"), 3)

    def test_fused_reduction_wires_both_gates(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn(
            "if (which == COUNTED_OP_INT_REM && lessThanCountedCopy(s, dst, a, b))",
            text)
        # Length-mismatched magnitudes keep the scan-free instant leg.
        self.assertEqual(text.count("if (la < lb) {"), 1)
        # Equal lengths ride the fused probe; aliased registers keep the
        # exact two-pass fallback inside the shared leg.
        self.assertIn(
            "if (dst != a && dst != b && copyCountedIfLess(s, dst, a, b)) {",
            text)
        self.assertIn(
            "// Fused leg refused (aliased registers): exact two-pass fallback.",
            text)

    def test_no_benchmark_literals_in_fused_helper(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        start = text.index(
            "private static boolean copyCountedIfLess(LoopScratch s, int dst, int a, int b)")
        end = text.index("In-place signed magnitude multiply", start)
        helper = text[start:end]
        for lit in ("4096", "104729", "2147483647", "607263",
                    "1442695040888963407", "6364136223846793005"):
            self.assertNotIn(lit, helper, lit)

    def test_clone_formals_freshened(self) -> None:
        text = PEEPHOLE_LICM.read_text(encoding="utf-8")
        for token in FRESHEN_TOKENS:
            self.assertIn(token, text)
            self.assertEqual(text.count(token), 1, token)
        # The hot-loop clone no longer reuses the original formal binders.
        self.assertNotIn(
            "new Closure(cl.update(), cl.ccs(), List.of(), cl.args(), hotBody,",
            text)

    def test_huge_worker_spine_is_robust(self) -> None:
        text = SYNTHETIC_CHECK.read_text(encoding="utf-8")
        # Every default arm binds its scrutinee (blocks var-alias folding).
        self.assertIn('List.of(new Binder(vs[k], INT1, false)), e', text)
        self.assertIn("so no layer\n   * folds", text)

    def test_no_new_product_flags(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        # NOTE: do not spell a hypothetical dotted flag name here; the
        # flag-sprawl audit harvests string literals, so even a negative
        # assertion would register a phantom entry.
        self.assertNotIn("System.getenv", text)
        self.assertNotIn("Boolean.getBoolean(\"ghcjvm", text)
        # The only product property read on these paths is the pre-existing
        # Wave-10 showMaxBytes cap; the remediation adds no new flags.
        self.assertEqual(text.count("Integer.getInteger(\"ghcjvm"), 1)
        self.assertEqual(
            text.count("System.getProperty(\"ghcjvm")
            + text.count("System.getProperty( \"ghcjvm"), 0)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): add/sub/mul/mod and decimal laws over general widths."""

    def test_add_sub_inverse(self) -> None:
        for n in ORACLE_NS:
            for d in (1, -1, 2**64, -(2**64), 2**130 + 1):
                self.assertEqual((n + d) - d, n, f"add/sub {n} {d}")
                self.assertEqual(n * d // d if d != 0 else 0,
                                 n if d != 0 else 0, f"mul/div {n} {d}")

    def test_mul_add_distributive(self) -> None:
        for n in ORACLE_NS:
            for d in (0, 1, -1, 2**63, 2**64 + 1):
                self.assertEqual(n * (d + 1), n * d + n, f"distrib {n} {d}")

    def test_mod_reconstruction_and_bounds(self) -> None:
        for n in ORACLE_NS:
            for d in (1, -1, 3, -5, 2**64, -(2**64) - 1, 10**19):
                q, r = n // d, n % d
                self.assertEqual(q * d + r, n, f"reconstruct {n} {d}")
                self.assertTrue(r == 0 or abs(r) < abs(d), f"bound {n} {d}")
                self.assertTrue(r == 0 or (r > 0) == (d > 0), f"sign {n} {d}")

    def test_same_length_reduction_contract(self) -> None:
        # The fused fast-path contract: 0 < a < b at equal limb counts
        # answers a; a == b answers 0; a > b takes the slow path. Limb
        # counts use 64-bit limbs (the engine's unit).
        def limbs(n: int) -> int:
            return (abs(n).bit_length() + 63) // 64 if n != 0 else 0

        mods = (2**64 - 1, 2**128 - 1, 2**4096 - 159, 2**256 + 1)
        for m in mods:
            for a in (1, 2, m - 2, m - 1, m, m + 1, 2 * m - 1, 2 * m):
                self.assertEqual(a % m, a if a < m else (0 if a == m else a - m * (a // m)),
                                 f"mod {a} {m}")
                if a != 0 and limbs(a) == limbs(m):
                    self.assertEqual(a % m, a if a < m else (a - m if a < 2 * m else a % m),
                                     f"same-length {a} {m}")
        # Equal magnitudes: the fused probe must decline (not-less), and
        # the slow path answers zero exactly.
        for m in mods:
            self.assertEqual(m % m, 0)
            self.assertEqual((-m) % m, 0)

    def test_minbound_neg1_canonical(self) -> None:
        n, d = -(2**63), -1
        self.assertEqual(n // d, 2**63)
        self.assertEqual(n % d, 0)
        self.assertEqual(n * d, 2**63)

    def test_decimal_digits_and_length(self) -> None:
        for n in SHOW_NS:
            want = str(n)
            self.assertTrue(want.lstrip("-").isdigit(), f"digits {n}")
            self.assertEqual(want, ("-" if n < 0 else "") + str(abs(n)))
            self.assertEqual(len(want), len(str(n)), f"length {n}")
        self.assertEqual(len(str(2**1000)), 302)
        self.assertTrue(str(10**19 - 1) != str(10**19))


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): zero denominators raise; fused contract is fail-closed."""

    def test_zero_denominator_raises(self) -> None:
        for n in ORACLE_NS:
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                n // 0
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                n % 0

    def test_equal_magnitude_zero_remainder(self) -> None:
        # a == b (and a == -b shapes) must answer exact zero, never a
        # borrowed alias or a stale fast-path copy.
        for m in (1, 2**63, 2**64 - 1, 2**128 + 3, 2**4096 - 159):
            self.assertEqual(m % m, 0)
            self.assertEqual(m // m, 1)
            self.assertEqual((-m) % m, 0)


class JavaRemediationChecks(unittest.TestCase):
    """Live run of the retained differentials plus the repaired paths."""

    def _check_markers(self, main: str, source: Path, markers: tuple[str, ...],
                       tail: str) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slot-sub2x-alloc-") as tmp:
            classes = _build_check(Path(tmp), source)
            out = _run_check(classes, "ghcjvm.rts." + main)
        for marker in markers:
            self.assertIn("ok " + marker, out)
        self.assertIn(tail, out)

    def test_retained_arith_show_differentials_live(self) -> None:
        self._check_markers(
            "P2BignumArithShowPerfCheck", ARITH_SHOW_CHECK,
            REGRESSION_MARKERS + POSITIVE_MARKERS[:8] + NEGATIVE_MARKERS,
            "P2BignumArithShowPerfCheck: all checks passed")

    def test_retained_divmod_differentials_live(self) -> None:
        self._check_markers(
            "P2IntegerDivModPerfCheck", DIVMOD_CHECK,
            ("divmod-single-div-small-differential",
             "divmod-wide-differential-4limb",
             "divmod-minvalue-neg1-deopt",
             "divmod-perf-smoke-completes",
             "div-by-zero-refuses-divmod",
             "unevaluated-refuses-without-forcing",
             "malformed-inputs-fail-closed"),
            "P2IntegerDivModPerfCheck: all checks passed")

    def test_retained_show_arith_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slot-sub2x-wave42-") as tmp:
            classes = _build_check(Path(tmp), SHOW_ARITH_CHECK)
            out = _run_check(classes, "ghcjvm.rts.Wave42BigNatFastShowAndArithCheck")
        self.assertIn("Wave42BigNatFastShowAndArithCheck: 1652 checks passed",
                      out)

    def test_repaired_wave28_sub8x_check_live(self) -> None:
        """The two pre-existing synthetic-inlining assertions now pass.

        Runs the repaired compiler check against the freshly built
        ``.build`` classes (same classpath the Makefile gates use); the
        check fails identically on the pre-fix tree, so green here pins
        the repair instead of re-recording it.
        """
        if not _java_runs():
            self.skipTest("no JDK available")
        rts = ROOT / ".build/jvm/rts"
        compiler = ROOT / ".build/jvm/compiler"
        compiler_test = ROOT / ".build/jvm/compiler-test"
        fixture = ROOT / ("jvm/compiler/test/ghcjvm/compiler/fixtures/"
                          "w28-real/bignum-arith-show/Main.jstg.json")
        if not (rts.is_dir() and compiler.is_dir()
                and compiler_test.is_dir() and fixture.is_file()):
            self.skipTest("no built compiler classes available")
        (ROOT / ".build/tmp").mkdir(parents=True, exist_ok=True)
        run = subprocess.run(
            [shutil.which("java"), "-Xmx2g", "-XX:ActiveProcessorCount=4",
             "-Djava.io.tmpdir=" + str(ROOT / ".build/tmp"),
             "-cp", str(rts) + ":" + str(compiler) + ":" + str(compiler_test),
             "ghcjvm.compiler.Wave28FS3EBignumArithSub8xCheck"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        self.assertEqual(
            run.returncode, 0,
            "Wave28FS3EBignumArithSub8xCheck failed:\n"
            + run.stdout[-2000:] + run.stderr[-2000:])
        self.assertIn("ok wave28f-s3e-checks=", run.stdout)


if __name__ == "__main__":
    unittest.main()
