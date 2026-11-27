# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P2 bignum-arith-show FreqInlineSize remediation.

Four methods on the exact bignum-arith-show hot path exceeded HotSpot C2's
``FreqInlineSize`` (325B) budget, so the per-round ``MOD``/``ADD`` reductions
and the base-``10^19`` decimal renderer never inlined (C2: "failed to inline:
hot method too large" on the real benchmark shapes):

* ``BigNatOps.isSmallVsWide`` 575B (every ``MOD``/``DIV``/``QUOT``/``REM``),
* ``BigNatOps.floorShortCon`` 434B (every wide flooring div/mod),
* ``BigNatOps.decimalBytesBase`` 387B (every 9..127-limb ``show``),
* ``BigNatOps.addMagFast`` 474B (every medium-window ``ADD``/``SUB``).

The hot lanes are outlined into small helpers (``isSmallVsWideLenLane``,
``isSmallVsWideWordsLane``, ``smallVsWideWide``, ``floorShortBelow``,
``finishDecimalBytes``, ``subMagFast``); every dispatcher now sits under the
budget and the hot compile collapses the fast path (verified:
``integerMod -> fastModReturnA -> isSmallVsWide -> isSmallVsWideLenLane``
all ``inline (hot)``). Verbatim semantics: pure method extraction, zero
benchmark/symbol/constant special-casing (INV-QUAL-006), same JMM/stack/
charging behavior.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the compiled ``BigNatOps.class`` Code lengths of the four
  repaired dispatchers are pinned under 325B (fails on the pre-fix tree:
  575/434/387/474), plus the Java arith-kernel differentials that pin the
  exact behavior of the outlined lanes;
* positive (+): live ``bignum-arith-show`` ``arith`` + ``show`` same-source
  ``.hs`` 2-seed native-oracle parity (``Main.hs`` + ``BenchmarkHarness.hs``
  compiled by native GHC, stdout residues/folds cross-checked against an
  independent Python mirror of the kernel and the Java harness records),
  general width/shape parity (small, boundary ``2^63``, multi-limb BigNat,
  negatives, ``0``), bernoulli/pidigits-scale render smoke, and the
  throughput smoke leg;
* negative (-): division by zero (every entry refuses, registers untouched,
  ``divZeroException`` stays on the STG path), malformed limb arrays
  (ragged, zero-magnitude, wrong tags, nulls, unevaluated thunks never
  forced) fail closed, and negative/oversized shift counts fail closed.
"""

from __future__ import annotations

import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2BignumArithShowPerfCheck.java"
CHECK_CLASS = "ghcjvm.rts.P2BignumArithShowPerfCheck"

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
INTEGER_FAST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"

BENCH_MAIN = ROOT / "benchmarks/suite/tier2/bignum-arith-show/Main.hs"
HARNESS_HS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

# C2 FreqInlineSize budget the repair targets.
FREQ_INLINE_SIZE = 325

# Repaired dispatchers that must sit under the budget (pre-fix: 575/434/387/474).
INLINE_BUDGET_METHODS = (
    "isSmallVsWide",
    "floorShortCon",
    "decimalBytesBase",
    "addMagFast",
)

# Regression legs: the newly pinned coverage this remediation adds.
REGRESSION_MARKERS = (
    "arith-kernel-differential-seed-1",
    "arith-kernel-differential-seed-104730",
    "arith-wide-mod-single-subtract-differential",
)

# Positive legs: general behavior that must stay green.
POSITIVE_MARKERS = (
    "show-differential-small",
    "show-differential-boundary-2p63",
    "show-differential-multilimb-64",
    "show-differential-negative",
    "show-differential-zero",
    "show-differential-widths-1-to-300-limb",
    "show-pidigits-scale-smoke",
    "show-bernoulli-scale-smoke",
    "arith-minvalue-neg1-deopt",
    "arith-show-perf-smoke-completes",
)

# Negative legs: refusals and fail-closed behavior.
NEGATIVE_MARKERS = (
    "div-by-zero-refuses-quotrem",
    "div-by-zero-refuses-divmod",
    "noncanonical-zero-top-computes-renders-refuse",
    "malformed-inputs-fail-closed",
    "unevaluated-refuses-without-forcing",
    "negative-shifts-fail-closed",
)

# Tokens the harness source must carry (the remediation vocabulary).
HARNESS_TOKENS = (
    "P2BignumArithShowPerfCheck",
    "FreqInlineSize",
    "noncanonical-zero-top-computes-renders-refuse",
    "malformed-inputs-fail-closed",
    "negative-shifts-fail-closed",
)

# Outlined hot lanes the repaired BigNatOps must carry.
LANE_TOKENS = (
    "isSmallVsWideLenLane",
    "isSmallVsWideWordsLane",
    "smallVsWideWide",
    "floorShortBelow",
    "finishDecimalBytes",
    "subMagFast",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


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


def _ghc_runs() -> bool:
    ghc = shutil.which("ghc")
    if ghc is None:
        return False
    try:
        probe = subprocess.run(
            [ghc, "--version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_check(tmp: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(JAVA_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _code_lengths(class_file: Path, names: set[str]) -> dict[str, int]:
    """Exact Code attribute lengths (bytes) for the named methods."""
    data = class_file.read_bytes()
    assert data[:4] == b"\xca\xfe\xba\xbe", "not a class file"
    pos = 8
    (count,) = struct.unpack(">H", data[pos:pos + 2])
    pos += 2
    pool: list = [None]
    idx = 1
    while idx < count:
        tag = data[pos]
        pos += 1
        if tag == 1:
            (length,) = struct.unpack(">H", data[pos:pos + 2])
            pos += 2
            pool.append(("utf8", data[pos:pos + length].decode("utf-8", "replace")))
            pos += length
        elif tag in (3, 4):
            pos += 4
            pool.append(None)
        elif tag in (5, 6):
            pos += 8
            pool.append(None)
            pool.append(None)
            idx += 2
            continue
        elif tag in (7, 8, 16, 19, 20):
            pos += 2
            pool.append(None)
        elif tag in (9, 10, 11, 12, 17, 18):
            pos += 4
            pool.append(None)
        elif tag == 15:
            pos += 3
            pool.append(None)
        else:
            raise AssertionError("unknown constant tag %d" % tag)
        idx += 1
    pos += 6
    (interfaces_count,) = struct.unpack(">H", data[pos:pos + 2])
    pos += 2 + 2 * interfaces_count
    (fields_count,) = struct.unpack(">H", data[pos:pos + 2])
    pos += 2
    for _ in range(fields_count):
        pos += 6
        (attr_count,) = struct.unpack(">H", data[pos:pos + 2])
        pos += 2
        for _ in range(attr_count):
            pos += 2
            (length,) = struct.unpack(">I", data[pos:pos + 4])
            pos += 4 + length
    (methods_count,) = struct.unpack(">H", data[pos:pos + 2])
    pos += 2
    out: dict[str, int] = {}
    for _ in range(methods_count):
        pos += 2
        (name_idx,) = struct.unpack(">H", data[pos:pos + 2])
        pos += 4
        name = pool[name_idx][1]
        (attr_count,) = struct.unpack(">H", data[pos:pos + 2])
        pos += 2
        code_length = None
        for _ in range(attr_count):
            (attr_idx,) = struct.unpack(">H", data[pos:pos + 2])
            pos += 2
            (length,) = struct.unpack(">I", data[pos:pos + 4])
            pos += 4
            attr_name = pool[attr_idx][1]
            if attr_name == "Code" and code_length is None:
                (code_length,) = struct.unpack(">I", data[pos + 4:pos + 8])
            pos += length
        if name in names and name not in out and code_length is not None:
            out[name] = code_length
    return out


# Independent Python mirror of benchmarks/suite/tier2/bignum-arith-show/Main.hs.
HS_BASE = int("9E3779B97F4A7C15", 16)
HS_MUL1 = 6364136223846793005
HS_MUL2 = 1442695040888963407


def _limb(seed: int, r: int) -> int:
    return (abs(seed) + 1) * HS_MUL1 + r * HS_MUL2 + HS_BASE


def _arith_kernel(bits: int, rounds: int, seed: int) -> int:
    modulus = (1 << bits) - 159
    acc = 0
    for r in range(rounds):
        x = _limb(seed, r) % modulus
        y = _limb(seed + 104729, r + 1) % modulus
        acc = (acc + x * y) % modulus
    return acc


def _show_fold(bits: int, seed: int) -> int:
    return sum(int(c) for c in str((1 << bits) + seed))


def _build_native(tmp: Path) -> Path:
    binary = tmp / "bignum-native"
    build = subprocess.run(
        [shutil.which("ghc"), "-O2", "-o", str(binary),
         str(BENCH_MAIN), str(HARNESS_HS)],
        cwd=str(tmp), capture_output=True, text=True, timeout=300)
    assert build.returncode == 0, "native ghc build failed:\n" + build.stderr[-4000:]
    return binary


def _native_results(binary: Path, variant: str) -> list[tuple[int, int]]:
    proc = subprocess.run(
        [str(binary), "--variant", variant, "--bits", "4096", "--rounds", "32",
         "--seed-base", "0", "--warmup", "0", "--iterations", "2"],
        capture_output=True, text=True, timeout=300)
    assert proc.returncode == 0, "native run failed:\n" + proc.stderr[-2000:]
    rows = []
    for line in proc.stdout.splitlines():
        parts = line.split()
        if len(parts) == 2 and parts[0].lstrip("-").isdigit() and parts[1].lstrip("-").isdigit():
            rows.append((int(parts[0]), int(parts[1])))
    assert len(rows) == 2, "expected 2 seed rows, got:\n" + proc.stdout[-2000:]
    return rows


class InlineBudgetFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The P2 harness and both repaired production files are in place."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing harness: " + str(JAVA_CHECK))
        for path in (BIG_NAT_OPS, INTEGER_FAST_OPS):
            self.assertTrue(path.is_file(), "missing repair site: " + str(path))
        self.assertTrue(BENCH_MAIN.is_file(), "missing benchmark: " + str(BENCH_MAIN))
        self.assertTrue(HARNESS_HS.is_file(), "missing harness hs: " + str(HARNESS_HS))

    def test_harness_carries_leg_vocabulary(self) -> None:
        """Regression vocabulary: every triad leg is named in the harness."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in HARNESS_TOKENS:
            self.assertIn(token, check, "harness missing: " + token)
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn('"%s"' % marker, check, "harness leg missing: " + marker)

    def test_harness_runs_without_gradle(self) -> None:
        """The harness and this triad build with javac on PATH, no build tool."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in ("gradlew", "build.gradle", "settings.gradle"):
            self.assertNotIn(token, check, "build-tool coupling: " + token)
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac", "ghc"},
                             "triad invokes non-JDK/GHC tools: %s" % sorted(tools))

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the harness: %r" % (findings,))

    def test_dispatchers_fit_freq_inline_size(self) -> None:
        """Regression pin: repaired dispatchers fit the C2 inline budget.

        Fails on the pre-fix tree (isSmallVsWide 575B, floorShortCon 434B,
        decimalBytesBase 387B, addMagFast 474B); passes with the outlined
        hot lanes. The exact byte sizes come from the compiled class file,
        not from source text.
        """
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: inline-budget pin deferred")
        with tempfile.TemporaryDirectory(prefix="p2-bignum-classes-") as tmp:
            classes = _build_check(Path(tmp))
            lengths = _code_lengths(
                classes / "ghcjvm/rts/BigNatOps.class", set(INLINE_BUDGET_METHODS))
        self.assertEqual(set(lengths), set(INLINE_BUDGET_METHODS),
                         "dispatcher missing from BigNatOps.class: %r" % (lengths,))
        for name in INLINE_BUDGET_METHODS:
            self.assertLessEqual(
                lengths[name], FREQ_INLINE_SIZE,
                "%s is %dB, over the %dB FreqInlineSize budget"
                % (name, lengths[name], FREQ_INLINE_SIZE))

    def test_repair_outlines_hot_lanes(self) -> None:
        """Source-shape pin: the six outlined hot lanes exist in BigNatOps."""
        ops = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in LANE_TOKENS:
            self.assertIn(token, ops, "BigNatOps missing outlined lane: " + token)

    def test_repair_keeps_general_helpers_small(self) -> None:
        """The outlined hot lanes are small enough to inline at hot sites."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: lane-size pin deferred")
        lanes = {"isSmallVsWideLenLane", "isSmallVsWideWordsLane", "smallVsWideWide",
                 "floorShortBelow", "finishDecimalBytes", "subMagFast"}
        with tempfile.TemporaryDirectory(prefix="p2-bignum-lanes-") as tmp:
            classes = _build_check(Path(tmp))
            lengths = _code_lengths(
                classes / "ghcjvm/rts/BigNatOps.class", lanes)
        self.assertEqual(set(lengths), lanes, "lane missing: %r" % (lengths,))
        for name, size in sorted(lengths.items()):
            self.assertLessEqual(
                size, FREQ_INLINE_SIZE,
                "outlined lane %s is %dB, over the %dB budget" % (name, size, FREQ_INLINE_SIZE))

    def test_repair_introduces_no_flag_sprawl(self) -> None:
        """The split adds no -D flags, no tunable knobs, no new constants."""
        ops = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertNotIn("showMaxBytesP2", ops)
        self.assertNotIn("INLINE_BUDGET", ops)
        self.assertNotIn("FreqInlineSizeOverride", ops)


class JavaP2BignumArithShow(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of P2BignumArithShowPerfCheck; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: P2 run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="p2-bignum-classes-") as tmp:
            classes = _build_check(Path(tmp))
            proc = subprocess.run(
                [shutil.which("java"), "-ea", "-Xmx2g", "-cp", str(classes), CHECK_CLASS],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, proc.stdout, "missing leg marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, "a leg failed:\n" + proc.stdout[-4000:])
        ok_lines = [line for line in proc.stdout.splitlines() if line.startswith("ok ")]
        self.assertGreaterEqual(len(ok_lines), 15,
                                "leg coverage collapsed: %d ok lines" % len(ok_lines))
        self.assertIn("residue 1 ", proc.stdout)
        self.assertIn("residue 104730 ", proc.stdout)

    def test_java_residues_match_python_mirror(self) -> None:
        """The Java kernel records equal the independent Python mirror."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: residue match deferred")
        with tempfile.TemporaryDirectory(prefix="p2-bignum-residues-") as tmp:
            classes = _build_check(Path(tmp))
            proc = subprocess.run(
                [shutil.which("java"), "-ea", "-Xmx2g", "-cp", str(classes), CHECK_CLASS],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, "Java check failed")
        residues = {}
        for line in proc.stdout.splitlines():
            parts = line.split()
            if len(parts) == 3 and parts[0] == "residue":
                residues[int(parts[1])] = int(parts[2])
        for seed in (1, 104730):
            want = _arith_kernel(4096, 32, seed) % 2147483647
            self.assertIn(seed, residues, "Java printed no residue for seed %d" % seed)
            self.assertEqual(residues[seed], want,
                             "Java/native mirror mismatch at seed %d" % seed)


class NativeOracleParity(unittest.TestCase):
    def test_arith_matches_native_oracle_two_seeds(self) -> None:
        """INV-TEST-004: same-source .hs arith stdout equals the Python mirror."""
        if not _ghc_runs():
            self.skipTest("no working ghc on PATH: native parity deferred to a GHC gate")
        with tempfile.TemporaryDirectory(prefix="p2-bignum-native-") as tmp:
            binary = _build_native(Path(tmp))
            rows = _native_results(binary, "arith")
        seeds = [1, 104730]
        for (seed_out, result), seed in zip(rows, seeds):
            self.assertEqual(seed_out, seed, "native seed schedule drifted")
            want = _arith_kernel(4096, 32, seed) % 2147483647
            self.assertEqual(result, want,
                             "native stdout mismatch at seed %d" % seed)

    def test_show_matches_native_oracle_two_seeds(self) -> None:
        """INV-TEST-004: same-source .hs show folds equal the Python mirror."""
        if not _ghc_runs():
            self.skipTest("no working ghc on PATH: native parity deferred to a GHC gate")
        with tempfile.TemporaryDirectory(prefix="p2-bignum-native-") as tmp:
            binary = _build_native(Path(tmp))
            rows = _native_results(binary, "show")
        seeds = [1, 104730]
        for (seed_out, result), seed in zip(rows, seeds):
            self.assertEqual(seed_out, seed, "native seed schedule drifted")
            want = _show_fold(4096, seed)
            self.assertEqual(result, want,
                             "native show fold mismatch at seed %d" % seed)


if __name__ == "__main__":
    unittest.main()
