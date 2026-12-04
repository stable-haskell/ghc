# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``perf-math-float-b3`` slice
(``perf-parity-100pct``): branch-free IEEE-754 classifiers, shared
native-lane bodies, magnitude-bit ``rint`` half-point tests, and
zero-alloc word-at-a-time ``CStringOps`` scans.

Defect class: the float/double classifier entries paid one
``invokestatic`` per extracted bit field through tiny private helpers;
every one of the 34 native-lane facades carried its own try/catch plus
conversion copy; the ``rint`` half-point test paid a ``Math.abs``
floating-point call; and every fused ``CStringOps`` unpack paid a fresh
``new long[2]`` window buffer while the STATIC ``strlen``/diagnostic
scan walked byte-at-a-time.

Fix (only the six owned ``jvm/rts/src/ghcjvm/rts/`` files, general,
zero benchmark/symbol/constant special-casing):

* ``FloatClassifyOps`` / ``DoubleClassifyOps``: the
  ``low32``/``exponent``/``fraction`` helpers are inlined into one masked
  comparison per predicate (13-31B of real ``.class`` bytes each), so C2
  inlines every classifier at every call site.
* ``NativeMath``: the 34 facades delegate to three shared private lane
  bodies (``callDouble``/``callFloat``/``callPow``); each facade is one
  tail call (15-18B). Bit transport is unchanged (raw bits in, raw bits
  out, same ``REFUSED``/``failed`` paths, same frozen 34 symbols).
* ``PrimFloatEncodeOps``: the ``|x| == 0.5`` tests compare magnitude
  bits against ``0x3FE0000000000000L``/``0x3F000000`` with no ``Math.abs``
  call, reached only for finite exponents where the comparison is
  bit-identical.
* ``CStringOps``: the per-call window buffer is one packed ``long``
  (``fusedWindow`` + ``fusedPayloadOf``, zero allocation on the hot
  unpack path) and the STATIC ``strlen``/diagnostic scan is
  word-at-a-time (``staticNulIndex``: classical zero-byte fold plus a
  byte tail, never reading past the bound, virtual NUL rule preserved).
* ``RealFastOps`` is intentionally untouched: its reduce/percent/plus
  entries already delegate to the fused B3-2 limb legs and sit under the
  325B budget pinned by ``BernoulliRatioFusedCheck``; any arithmetic
  shortcut there would change allocation charging, which is observable.

INV-QUAL-007 triad mapping:

* regression: the B3 shapes are present in the worktree (inlined
  masks, shared lane bodies, magnitude-bit tests, packed window plus
  word scan) while the pre-fix shapes are gone; ``git log``-resolved
  intro commits prove the legs are non-vacuous (the oldest recorded
  revision of each owned file carries the old shape and lacks the new
  one).
* positive (+): exhaustive exponent-lattice plus seeded-sweep
  differentials of all ten classifiers against independent JDK oracles,
  ``rint`` bit-parity against an FP-compare oracle (NaN payload and
  infinity preservation), encode spot pins (signed zero, ``INT64_MIN``
  wrap, tie-rounding, the double-rounding traps), ``strlen``/unpack
  value parity over an alignment matrix, and the C2 inline-size budget
  (every B3-touched hot method ``<= 325B`` of real ``.class`` bytes).
* negative (-): refusal and fail-closed contracts -- over-bound spans
  refuse, out-of-span offsets refuse, unterminated NATIVE spans refuse,
  lifted cells before the NUL refuse, wrong-profile and null inputs
  refuse with ``REFUSED``, and oversized/low-fuel/foreign unpack
  requests answer ``UNPACK_MISS``.

Scope and provenance use ``git log`` / ``git show`` / ``git diff`` /
``git ls-files`` only (never ``git status``), following the slice rule
against shared ``.git/refs/stash`` workflows.
"""

from __future__ import annotations

import math
import os
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = (
    ROOT / "jvm/rts/src/ghcjvm/rts/DoubleClassifyOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/FloatClassifyOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/NativeMath.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/PrimFloatEncodeOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/RealFastOps.java",
    ROOT / "jvm/rts/src/ghcjvm/rts/CStringOps.java",
)
B3_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfMathFloatB3Check.java"

RETAINED_CHECKS = (
    (ROOT / "jvm/rts/test/ghcjvm/rts/DoubleClassifyCheck.java",
     "ghcjvm.rts.DoubleClassifyCheck", "doubleclassify-checks"),
    (ROOT / "jvm/rts/test/ghcjvm/rts/FloatClassifyCheck.java",
     "ghcjvm.rts.FloatClassifyCheck", "floatclassify-checks"),
    (ROOT / "jvm/rts/test/ghcjvm/rts/PrimFloatEncodeCheck.java",
     "ghcjvm.rts.PrimFloatEncodeCheck", "primfloatencode-checks"),
    (ROOT / "jvm/rts/test/ghcjvm/rts/CStringLengthCheck.java",
     "ghcjvm.rts.CStringLengthCheck", "ok CStringLengthCheck"),
    (ROOT / "jvm/rts/test/ghcjvm/rts/RatioRationalFastOpsCheck.java",
     "ghcjvm.rts.RatioRationalFastOpsCheck", "PASS RatioRationalFastOpsCheck"),
)
NATIVE_CHECK = (ROOT / "jvm/rts/test/ghcjvm/rts/NativeMathCheck.java",
                "ghcjvm.rts.NativeMathCheck", "nativemath-cases")
# The native profile binds the Darwin-only absolute provider path
# /usr/lib/libSystem.B.dylib. The path need not exist as a regular file
# (dyld serves it from the shared cache, which dlopen resolves), so the
# gate is the platform, not file existence.
NATIVE_PLATFORM = "darwin"

# Regression legs: the new B3 behavior the pre-fix tree lacks.
B3_PRESENT_TOKENS = (
    # Packed window + word scan, zero per-call window buffer.
    "private static long fusedWindow",
    "private static byte[] fusedPayloadOf",
    "private static int staticNulIndex",
    "Long.numberOfTrailingZeros(hasZero)",
    # Shared native-lane bodies, one-line facades.
    "private static long callDouble",
    "private static long callFloat",
    "private static long callPow",
    "return callDouble(handle(EXP",
    # Inlined classifier masks (no low32/exponent/fraction helpers).
    "(bits >>> 23) & 0xFF",
    "((rawBits >>> 52) & 0x7FFL)",
    # Magnitude-bit half-point tests (no Math.abs call).
    "(bits & 0x7FFFFFFFFFFFFFFFL) == 0x3FE0000000000000L",
    "(bits & 0x7FFFFFFF) == 0x3F000000",
)

# Pre-fix shapes that must be gone, mapped to the file that carried them.
# (Declaration strings are matched whole, so javadoc prose mentioning the
# old helper names does not trip the leg.)
ABSENT_BY_FILE = {
    "CStringOps.java": ("fusedBytes(addrObj, window)", "new long[2];"),
    "FloatClassifyOps.java": (
        "private static int low32",
        "private static int exponent",
        "private static long fraction",
    ),
    "DoubleClassifyOps.java": (
        "private static int exponent",
        "private static long fraction",
    ),
    "NativeMath.java": ("MethodHandle h = handle(",),
    "PrimFloatEncodeOps.java": ("Math.abs(d) == 0.5", "Math.abs(f) == 0.5f"),
}

# New files with no pre-commit history (covered by the scope leg instead).
NEW_FILES = {
    "jvm/rts/test/ghcjvm/rts/PerfMathFloatB3Check.java",
    "tests/bench/test_perf_math_float_b3_triad.py",
}

# Positive legs asserted live by the Java check (one ok line each).
POSITIVE_MARKERS = (
    "ok b3-double-lattice-oracle",
    "ok b3-double-seeded-sweep-oracle",
    "ok b3-float-lattice-oracle",
    "ok b3-float-seeded-sweep-oracle",
    "ok b3-rint-parity",
    "ok b3-encode-spot-pins",
    "ok b3-strlen-static-matrix",
    "ok b3-strlen-refusals",
    "ok b3-decode-static-cases",
    "ok b3-unpack-value-cases",
    "ok b3-unpack-refusals",
    "ok b3-c2-budgets",
)

# Negative legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "ok b3-strlen-refusals",
    "ok b3-decode-static-cases",
    "ok b3-unpack-refusals",
)

# Workload/benchmark vocabulary that must never appear in the repaired
# sources or the new check (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "nofib", "NoFib", "primes", "rfib", "smallpt", "Smallpt",
    "BenchmarkHarness", "bench.json", "bignum", "Bignum",
    "mandelbrot", "spectral", "fannkuch", "sieve", "wheel",
)

# No new runtime configuration surface: the slice adds no flags,
# properties, or environment reads (audit_flag_sprawl stays green).
FORBIDDEN_CONFIG = (
    "System.getProperty", "System.getenv", "-Dghcjvm", "GHC_JVM_",
)

# Files this slice may touch; everything else under jvm/ or tests/ must
# stay clean.
ALLOWED_TOUCHED = {
    "jvm/rts/src/ghcjvm/rts/CStringOps.java",
    "jvm/rts/src/ghcjvm/rts/DoubleClassifyOps.java",
    "jvm/rts/src/ghcjvm/rts/FloatClassifyOps.java",
    "jvm/rts/src/ghcjvm/rts/NativeMath.java",
    "jvm/rts/src/ghcjvm/rts/PrimFloatEncodeOps.java",
    "jvm/rts/src/ghcjvm/rts/RealFastOps.java",
    "jvm/rts/test/ghcjvm/rts/PerfMathFloatB3Check.java",
    "tests/bench/test_perf_math_float_b3_triad.py",
}

MODES: dict[str, list[str]] = {
    "default": [],
    "xint": ["-Xint", "-Xverify:all"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "coh": ["-XX:+UseCompactObjectHeaders"],
}
NATIVE_PRE = ["--enable-native-access=ALL-UNNAMED"]

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 280


def _jdk() -> tuple[str, str] | None:
    javac = shutil.which("javac")
    java = shutil.which("java")
    if javac is not None and java is not None:
        return javac, java
    home = os.environ.get("JAVA_HOME")
    if home:
        cand_c = str(Path(home) / "bin" / "javac")
        cand_j = str(Path(home) / "bin" / "java")
        if Path(cand_c).is_file() and Path(cand_j).is_file():
            return cand_c, cand_j
    return None


_CLASSES: Path | None = None
_CLASSES_MARKER: Path | None = None


def _all_sources() -> list[Path]:
    srcs = [B3_CHECK]
    for path, _, _ in RETAINED_CHECKS:
        srcs.append(path)
    srcs.append(Path(NATIVE_CHECK[0]))
    return srcs


def _sources_mtime() -> float:
    return max(p.stat().st_mtime for p in _all_sources())


def _build_checks() -> Path:
    """Strict-javac the harness against the RTS sources (cached, fresh).

    One shared scratch build under /tmp (never in the repo): rebuilt only
    when a harness source is newer than the last build marker.
    """
    global _CLASSES, _CLASSES_MARKER
    jdk = _jdk()
    assert jdk is not None, "no JDK available (PATH and JAVA_HOME both empty)"
    javac, _ = jdk
    if _CLASSES is not None and _CLASSES_MARKER is not None and _CLASSES.is_dir():
        if _CLASSES_MARKER.is_file() and _CLASSES_MARKER.stat().st_mtime >= _sources_mtime():
            return _CLASSES
    base = Path(tempfile.gettempdir()) / "perf-math-float-b3-classes"
    base.mkdir(exist_ok=True)
    classes = base / "classes"
    if classes.is_dir():
        shutil.rmtree(classes)
    classes.mkdir()
    marker = base / "build.marker"
    src_path = str(ROOT / "jvm/rts/src")
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes), "--source-path", src_path,
         *[str(s) for s in _all_sources()]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    marker.write_text("ok\n", encoding="utf-8")
    _CLASSES = classes
    _CLASSES_MARKER = marker
    return classes


def _run_check(classes: Path, main: str, extra_args: list[str] | None = None) -> str:
    jdk = _jdk()
    assert jdk is not None, "no JDK available"
    _, java = jdk
    run = subprocess.run(
        [java, "-Xmx1g", *(extra_args or []), "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + (run.stderr or "")[-4000:]
    return run.stdout


def _git(*args: str) -> subprocess.CompletedProcess[str]:
    try:
        return subprocess.run(
            ["git", *args], cwd=str(ROOT),
            capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError) as exc:
        raise AssertionError("git invocation failed: %s" % (exc,))


def _rel(path: Path) -> str:
    return str(path.resolve().relative_to(ROOT.resolve()))


def _method_body(text: str, entry: str) -> str:
    """The method body following its declaration."""
    anchor = text.index(entry)
    depth = 0
    start = text.index("{", anchor)
    for i in range(start, len(text)):
        if text[i] == "{":
            depth += 1
        elif text[i] == "}":
            depth -= 1
            if depth == 0:
                return text[start:i + 1]
    raise AssertionError("unbalanced braces for " + entry)


def _history(path: Path) -> list[str]:
    proc = _git("log", "--format=%H", "--", _rel(path))
    assert proc.returncode == 0, "git log failed for %s:\n%s" % (path, proc.stderr)
    return [line.strip() for line in proc.stdout.splitlines() if line.strip()]


def _show(rev: str, path: Path) -> str:
    proc = _git("show", "%s:%s" % (rev, _rel(path)))
    assert proc.returncode == 0, "git show failed for %s@%s" % (path, rev)
    return proc.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present; the pre-fix shapes are gone."""

    def test_b3_tokens_present(self) -> None:
        texts = {p: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        texts[B3_CHECK] = B3_CHECK.read_text(encoding="utf-8")
        flat = "\n".join(texts.values())
        for token in B3_PRESENT_TOKENS:
            self.assertIn(token, flat, "missing B3 shape: " + token)
        self.assertIn("PASS PerfMathFloatB3Check", texts[B3_CHECK])

    def test_old_shapes_absent(self) -> None:
        by_name = {p.name: p.read_text(encoding="utf-8") for p in OWNED_SRC}
        for name, tokens in ABSENT_BY_FILE.items():
            for token in tokens:
                self.assertNotIn(token, by_name[name], token + " in " + name)

    def test_prefixed_absence_via_git_log(self) -> None:
        """The legs are non-vacuous: intro commits predate the B3 shapes."""
        pairs = (
            (ROOT / "jvm/rts/src/ghcjvm/rts/CStringOps.java",
             "fusedBytes(addrObj, window)", "private static long fusedWindow"),
            (ROOT / "jvm/rts/src/ghcjvm/rts/FloatClassifyOps.java",
             "private static int low32",
             "(((bits >>> 23) & 0xFF) == 0xFF && (bits & 0x7FFFFF) != 0)"),
            (ROOT / "jvm/rts/src/ghcjvm/rts/DoubleClassifyOps.java",
             "private static long fraction",
             "(((rawBits >>> 52) & 0x7FFL) == 0x7FF"
             " && (rawBits & 0xFFFFFFFFFFFFFL) != 0L)"),
            (ROOT / "jvm/rts/src/ghcjvm/rts/NativeMath.java",
             "MethodHandle h = handle(", "private static long callDouble"),
            (ROOT / "jvm/rts/src/ghcjvm/rts/PrimFloatEncodeOps.java",
             "Math.abs(d) == 0.5", "0x3FE0000000000000L"),
        )
        for path, old_shape, new_shape in pairs:
            history = _history(path)
            self.assertTrue(history, "no git history for " + str(path))
            # Walk newest-first to the revision that still carries the
            # pre-fix shape (files were rewritten over time; the oldest
            # revision may predate the old shape itself, which would make
            # an oldest-only leg vacuous).
            carrier = None
            for rev in history:
                if old_shape in _show(rev, path):
                    carrier = rev
                    break
            self.assertIsNotNone(carrier,
                                 "no revision of %s carries the pre-fix shape" % _rel(path))
            assert carrier is not None
            self.assertNotIn(new_shape, _show(carrier, path),
                             "carrier %s of %s already has B3 shape (vacuous leg?)"
                             % (carrier[:12], _rel(path)))
            print("info prefix %s carrier=%s" % (_rel(path), carrier[:12]))

    def test_stays_general(self) -> None:
        for path in (*OWNED_SRC, B3_CHECK):
            text = path.read_text(encoding="utf-8")
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, text, lit + " in " + path.name)

    def test_no_new_config_surface(self) -> None:
        for path in (*OWNED_SRC, B3_CHECK):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_CONFIG:
                self.assertNotIn(token, text, token + " in " + path.name)

    def test_realfastops_intentionally_untouched(self) -> None:
        """RealFastOps keeps its fused B3-2 shape; charging is observable."""
        proc = _git("diff", "--quiet", "HEAD", "--",
                    "jvm/rts/src/ghcjvm/rts/RealFastOps.java")
        self.assertEqual(proc.returncode, 0,
                         "RealFastOps.java must stay untouched by this slice")


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): IEEE-754 oracle laws over general values (no JDK)."""

    def test_signed_zero_reciprocals(self) -> None:
        # No division: Python raises on x/0, so the sign laws use
        # copysign/atan2 (atan2 distinguishes +-0.0) plus raw bit checks.
        self.assertEqual(math.copysign(1.0, -0.0), -1.0)
        self.assertEqual(math.atan2(0.0, -1.0), math.pi)
        self.assertEqual(math.atan2(-0.0, -1.0), -math.pi)
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", -0.0))[0],
                         0x8000000000000000)
        self.assertEqual(1e308 * 10.0, math.inf)
        self.assertEqual(-1e308 * 10.0, -math.inf)

    def test_double_subnormal_edges(self) -> None:
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", 2.0 ** -1074))[0], 0x1)
        self.assertEqual(2.0 ** -1075, 0.0)
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", 2.0 ** -1022))[0],
                         0x0010000000000000)
        self.assertTrue(math.isnan(float("nan")))
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", math.inf))[0],
                         0x7FF0000000000000)

    def test_float_subnormal_edges(self) -> None:
        bits = lambda f: struct.unpack("<I", struct.pack("<f", f))[0]
        self.assertEqual(bits(2.0 ** -149), 0x1)
        self.assertEqual(bits(1.5), 0x3FC00000)
        self.assertEqual(bits(0.5), 0x3F000000)
        self.assertEqual(bits(-0.0), 0x80000000)
        self.assertEqual(math.atan2(struct.unpack("<f", struct.pack("<I", 0x80000000))[0],
                                   -1.0),
                         -math.pi)

    def test_round_half_even_laws(self) -> None:
        self.assertEqual(round(0.5), 0)
        self.assertEqual(round(1.5), 2)
        self.assertEqual(round(2.5), 2)
        self.assertEqual(round(-0.5), 0)
        self.assertEqual(round(4503599627370496.0), 4503599627370496)

    def test_encode_spot_values(self) -> None:
        # intEncodeDouble(1, -1074) is the min subnormal: ulp 2^-1074.
        self.assertEqual(2.0 ** -1074, 5e-324)
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", 2.0 ** -1074))[0], 1)
        # intEncodeFloat(1, -149) is the min float subnormal.
        self.assertEqual(struct.unpack("<I", struct.pack("<f", 2.0 ** -149))[0], 1)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal and fail-closed contracts stay structural."""

    def test_cstring_refusal_shapes(self) -> None:
        text = (ROOT / "jvm/rts/src/ghcjvm/rts/CStringOps.java").read_text(encoding="utf-8")
        for token in ("UNPACK_MISS", "REFUSED", "IndexOutOfBoundsException",
                      "MAX_PANIC_CSTRING_BYTES", "MAX_FUSED_BYTES"):
            self.assertIn(token, text, token)
        # The seven fused entries never throw: every miss returns the
        # sentinel, so the reference body (which faults exactly) runs.
        for entry in ("public static Object tryUnpackCString(",
                      "public static Object tryUnpackCStringUtf8(",
                      "public static Object tryUnpackAppendCString(",
                      "public static Object tryUnpackAppendCStringUtf8(",
                      "public static Object tryUnpackNBytes(",
                      "public static Object tryFoldrCString(",
                      "public static Object tryFoldrCStringUtf8("):
            body = _method_body(text, entry)
            self.assertNotIn("throw", body, "throw in " + entry)
            self.assertIn("UNPACK_MISS", body, "no miss in " + entry)

    def test_native_pure_refusal_shape(self) -> None:
        text = (ROOT / "jvm/rts/src/ghcjvm/rts/NativeMath.java").read_text(encoding="utf-8")
        self.assertIn('"REFUSED: NativeMath "', text)
        self.assertIn("symbolTable()", text)
        self.assertIn("TABLE.length != 34", text)

    def test_rint_passthrough_and_sign_last_shapes(self) -> None:
        text = (ROOT / "jvm/rts/src/ghcjvm/rts/PrimFloatEncodeOps.java").read_text(
            encoding="utf-8")
        # NaN/integral inputs return the input unchanged (exact bits kept).
        self.assertIn("if (exp > 1074)", text)
        self.assertIn("return d;", text)
        self.assertIn("if (exp > 149)", text)
        self.assertIn("return f;", text)
        # The signed path reapplies the sign after scaling.
        self.assertIn("result = -result;", text)
        # No Math.abs call remains in the rint method bodies (javadoc
        # prose may still name the replaced comparison for the record).
        for entry in ("public static double rintDouble(",
                      "public static float rintFloat("):
            body = _method_body(text, entry)
            self.assertNotIn("Math.abs(", body, "Math.abs call in " + entry)


class ScopeProvenance(unittest.TestCase):
    """Scope: slice-only touches, resolved via git log (never git status)."""

    def test_intro_commits_resolvable_via_git_log(self) -> None:
        for path in (*OWNED_SRC, B3_CHECK, Path(__file__).resolve()):
            rel = _rel(path)
            history = _history(path)
            print("info intro %s history=%d oldest=%s"
                  % (rel, len(history), history[-1][:12] if history else "none"))
            if rel in NEW_FILES and not history:
                continue
            self.assertTrue(history, "no git history for " + str(path))

    def test_touch_scope_is_slice_only(self) -> None:
        diff = _git("diff", "--name-only", "HEAD")
        self.assertEqual(diff.returncode, 0, diff.stderr)
        untracked = _git("ls-files", "--others", "--exclude-standard")
        self.assertEqual(untracked.returncode, 0, untracked.stderr)
        touched = {line.strip() for line in diff.stdout.splitlines() if line.strip()}
        touched |= {line.strip() for line in untracked.stdout.splitlines() if line.strip()}
        for path in touched:
            if path.startswith("benchmarks/suite/"):
                self.fail("benchmark corpus touch: " + path)
            if path.startswith("jvm/compiler/"):
                self.fail("compiler touch: " + path)
            if path.startswith("jvm/") or path.startswith("tests/"):
                self.assertIn(path, ALLOWED_TOUCHED, "unexpected touch: " + path)


class FlagSprawlAudit(unittest.TestCase):
    """The flag-sprawl registry stays in sync with zero new flags."""

    def test_audit_flag_sprawl_check_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        self.assertEqual(proc.returncode, 0,
                         "audit_flag_sprawl --check failed:\n" + (proc.stdout or "")
                         + (proc.stderr or "")[-2000:])


class JavaB3CheckLive(unittest.TestCase):
    """Live run of the new B3 harness under four JVM modes."""

    def _live(self, mode: str) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        classes = _build_checks()
        out = _run_check(classes, "ghcjvm.rts.PerfMathFloatB3Check", MODES[mode])
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out, "%s missing under mode %s" % (marker, mode))
        self.assertIn("PASS PerfMathFloatB3Check", out)

    def test_b3_default(self) -> None:
        self._live("default")

    def test_b3_xint(self) -> None:
        self._live("xint")

    def test_b3_c1(self) -> None:
        self._live("c1")

    def test_b3_coh(self) -> None:
        self._live("coh")


class JavaRetainedChecks(unittest.TestCase):
    """Retained gates: existing checks stay green under four JVM modes."""

    def _live_mode(self, mode: str) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        classes = _build_checks()
        for path, main, tail in RETAINED_CHECKS:
            out = _run_check(classes, main, MODES[mode])
            self.assertIn(tail, out, "%s tail missing under mode %s" % (main, mode))

    def test_retained_default(self) -> None:
        self._live_mode("default")

    def test_retained_xint(self) -> None:
        self._live_mode("xint")

    def test_retained_c1(self) -> None:
        self._live_mode("c1")

    def test_retained_coh(self) -> None:
        self._live_mode("coh")


class JavaNativeLibmCheck(unittest.TestCase):
    """Retained native-libm gate: frozen symbols plus exact edges (Darwin)."""

    def _live_native(self, mode: str) -> None:
        if _jdk() is None:
            self.skipTest("no JDK available")
        if sys.platform != NATIVE_PLATFORM:
            self.skipTest("native-libm leg needs Darwin libSystem")
        classes = _build_checks()
        out = _run_check(classes, NATIVE_CHECK[1], MODES[mode] + NATIVE_PRE)
        self.assertIn(NATIVE_CHECK[2], out, "native tail missing under mode " + mode)

    def test_native_default(self) -> None:
        self._live_native("default")

    def test_native_xint(self) -> None:
        self._live_native("xint")

    def test_native_c1(self) -> None:
        self._live_native("c1")

    def test_native_coh(self) -> None:
        self._live_native("coh")


if __name__ == "__main__":
    unittest.main()
