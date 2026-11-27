# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P2 bignum + FFI downcall remediation.

Remediates the Wave 39 -> Wave 40 warm-ratio regressions flagged in
``docs/reports/remediation-backlog.json`` for ``bignum-arith-show:arith``
(+49.8%), ``bignum-arith-show:show`` (+69.9%),
``ffi-downcall-upcall:safe-downcall`` (+33.1%),
``ffi-downcall-upcall:unsafe-downcall`` (+34.7%), and
``ffi-downcall-upcall:foreignptr-finalize`` (+42.3%).

Three general (zero benchmark/symbol/constant special-casing per
INV-QUAL-006), verifiable production fixes:

* ``BigNatOps`` rents the per-thread decimal ``ShowScratch`` through 72
  limbs (was 32), so 9..72-limb shows -- including the exact 65-limb
  4096-bit-plus-seed ``showKernel`` shape -- render with zero work-copy,
  chunk-vector, or top-chunk scratch allocation; wider shapes allocate
  exact-size buffers on identical arithmetic. The ``2 * CAP + 8`` chunk
  vector provably covers the ``eff + 1`` worst case, and the hot
  ``decimalBytesBase`` dispatcher stays at 282B (under C2's 325B
  ``FreqInlineSize``).
* ``ForeignPtrOps.addConcFinalizer`` resolves the install cell and the
  weak key without the per-call two-element carrier array (two
  deterministic walks over the same unchanged input agree exactly);
  the 337B ``resolveCell`` splits into 42B/47B/246B helpers with the
  entry at 245B.
* ``UnsafeFfiFastPath`` links every pre-bound leaf through one shared
  ``linkLeaf`` helper over a single ``Linker`` instance (3x70B copies
  become 55B + 3x21B) with identical fail-closed latching.

INV-QUAL-007 triad mapping:

* regression: the compiled ``.class`` Code lengths of every touched
  dispatcher stay under the 325B budget (parsed independently from the
  class bytes), the rented-window source pins hold
  (``SHOW_SCRATCH_LIMB_CAP == 72``, no ``new Object[]`` carrier left in
  ``ForeignPtrOps``), and the retained ``P2BignumArithShowPerfCheck`` /
  ``Wave42UnsafeFfiFastPathCheck`` / ``Wave34AX`` harnesses stay green
  over the refactored code;
* positive (+): exact multi-seed stdout parity of the canonical
  same-source ``.hs`` benchmarks (native GHC oracle vs the independent
  Python mirror below, two seed bases each) for ``arith``, ``show``,
  ``unsafe-downcall``, ``safe-downcall``, ``foreignptr-finalize``, and
  ``callback``, plus live rented-path ``BigNatOps`` differentials
  against ``BigInteger`` (exact 65-limb kernel magnitudes and
  rent/alloc/DC/BigInteger leg boundaries) and unified-linker
  handle/type/value agreement;
* negative (-): null/empty/unknown symbols and signatures, ``safe``,
  dynamic, wrapper, and pointer-lane shapes, and the non-allowlisted
  benchmark helpers (``bench_transform``, ``bench_call_cb``,
  ``bench_noop``) refuse without throwing; zero-shape magnitudes
  render ``"0"``; safe/unsafe oracle rows agree bit-for-bit.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2BignumFfiRemediationCheck.java"
WAVE42_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42UnsafeFfiFastPathCheck.java"
WAVE34AX_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave34AXMutVarCasAndForeignPtrFinalizeCheck.java"
ARITH_SHOW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2BignumArithShowPerfCheck.java"

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
FOREIGN_PTR_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java"
UNSAFE_FFI = ROOT / "jvm/rts/src/ghcjvm/rts/UnsafeFfiFastPath.java"

BN_MAIN = ROOT / "benchmarks/suite/tier2/bignum-arith-show/Main.hs"
FFI_MAIN = ROOT / "benchmarks/suite/tier3/ffi-downcall-upcall/Main.hs"
FFI_HELPER_C = ROOT / "benchmarks/suite/tier3/ffi-downcall-upcall/ffi_helper.c"
HARNESS_HS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

# C2 FreqInlineSize budget the remediation pins.
FREQ_INLINE_SIZE = 325

# Regression legs live in the Java check output.
REGRESSION_MARKERS = (
    "p2rem-show-65limb-seed0-is-65",
    "p2rem-show-65limb-seed1-is-65",
    "p2rem-show-65limb-seed104730-is-65",
    "p2rem-budget-decimalBytesBase-le325",
    "p2rem-budget-decimalBytesTiny-le325",
    "p2rem-budget-decimalBytesDC-le325",
    "p2rem-budget-finishDecimalBytes-le325",
    "p2rem-budget-addConcFinalizer-le325",
    "p2rem-budget-resolveContents-le325",
    "p2rem-budget-findContentsInN-le325",
    "p2rem-budget-linkLeaf-le325",
    "p2rem-budget-linkIntToInt-le325",
    "p2rem-budget-isUnsafeFastEligible-le325",
    "p2rem-budget-addConcFinalizerFast-le325",
)

# Positive legs live in the Java check output.
POSITIVE_MARKERS = (
    "p2rem-show-65limb-seed0",
    "p2rem-show-65limb-seed1",
    "p2rem-show-65limb-seed104730",
    "p2rem-show-width-1",
    "p2rem-show-width-8",
    "p2rem-show-width-9",
    "p2rem-show-width-32",
    "p2rem-show-width-33",
    "p2rem-show-width-64",
    "p2rem-show-width-65",
    "p2rem-show-width-72",
    "p2rem-show-width-73",
    "p2rem-show-width-128",
    "p2rem-show-width-129",
    "p2rem-show-width-300",
    "p2rem-show-minvalue-limb",
    "p2rem-ffi-prebound-abs",
    "p2rem-ffi-prebound-labs",
    "p2rem-ffi-prebound-llabs",
    "p2rem-ffi-prebound-fabs",
    "p2rem-ffi-type-abs",
    "p2rem-ffi-type-labs",
    "p2rem-ffi-type-fabs",
    "p2rem-ffi-values-agree",
)

# Negative legs live in the Java check output.
NEGATIVE_MARKERS = (
    "p2rem-ffi-refuse-null",
    "p2rem-ffi-refuse-empty",
    "p2rem-ffi-refuse-bench-helper",
    "p2rem-ffi-refuse-contract",
    "p2rem-show-empty-is-zero",
    "p2rem-show-zeros-is-zero",
)

# Repair vocabulary the production files must carry.
BIGNAT_TOKENS = (
    "SHOW_SCRATCH_LIMB_CAP",
    "resolveContents",
    "findContentsInN",
    "linkLeaf",
    "FFM_LINKER",
)

# Benchmark-helper names that must never appear in the repaired RTS files.
FORBIDDEN_TOKENS = (
    "bench_transform",
    "bench_call_cb",
    "bench_noop",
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


def _build_checks(tmp: Path) -> Path:
    """Strict-javac the triad harness plus retained checks; no gradle."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(JAVA_CHECK), str(WAVE42_CHECK), str(WAVE34AX_CHECK),
         str(ARITH_SHOW_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, native_access: bool) -> "subprocess.CompletedProcess[str]":
    cmd = [shutil.which("java")]
    if native_access:
        cmd.append("--enable-native-access=ALL-UNNAMED")
    cmd += ["-ea", "-Xmx2g", "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=300)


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


# Independent Python mirrors of the canonical benchmark kernels.
HS_BASE = int("9E3779B97F4A7C15", 16)
HS_MUL1 = 6364136223846793005
HS_MUL2 = 1442695040888963407
FFI_MUL = 2654435761
FFI_ADD = 1013904223
M32 = 0xFFFFFFFF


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


def _bench_transform(x: int) -> int:
    return (x * FFI_MUL + FFI_ADD) & M32


def _seed_for(base: int, i: int) -> int:
    return 1 + ((base + 104729 * i) % 2147483646)


def _downcall_sum(seed: int, calls: int) -> int:
    return sum(_bench_transform((seed + i) & M32) for i in range(calls))


def _callback_sum(seed: int, calls: int) -> int:
    return sum(((seed + i) * 3 + 7) & M32 for i in range(calls))


def _build_native(tmp: Path, name: str, extra: list[str]) -> Path:
    binary = tmp / name
    build = subprocess.run(
        [shutil.which("ghc"), "-O2", "-odir", str(tmp), "-hidir", str(tmp),
         "-o", str(binary)] + extra,
        cwd=str(tmp), capture_output=True, text=True, timeout=300)
    assert build.returncode == 0, "native ghc build failed:\n" + build.stderr[-4000:]
    return binary


def _native_rows(binary: Path, args: list[str]) -> list[tuple[int, int]]:
    proc = subprocess.run(
        [str(binary)] + args, capture_output=True, text=True, timeout=300)
    assert proc.returncode == 0, "native run failed:\n" + proc.stderr[-2000:]
    rows = []
    for line in proc.stdout.splitlines():
        parts = line.split()
        if len(parts) == 2 and parts[0].lstrip("-").isdigit() and parts[1].lstrip("-").isdigit():
            rows.append((int(parts[0]), int(parts[1])))
    return rows


class InlineBudgetFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The harness and all three repaired production files are in place."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing harness: " + str(JAVA_CHECK))
        for path in (BIG_NAT_OPS, FOREIGN_PTR_OPS, UNSAFE_FFI):
            self.assertTrue(path.is_file(), "missing repair site: " + str(path))
        for path in (BN_MAIN, FFI_MAIN, FFI_HELPER_C, HARNESS_HS):
            self.assertTrue(path.is_file(), "missing benchmark: " + str(path))

    def test_harness_carries_leg_vocabulary(self) -> None:
        """Regression vocabulary: every triad leg is named in the harness.

        Parameterized legs (seed/width suffixes) are assembled in the
        harness, so their static prefixes are pinned instead of each
        expansion.
        """
        check = JAVA_CHECK.read_text(encoding="utf-8")
        dynamic = ("p2rem-show-65limb-seed", "p2rem-show-width-", "p2rem-budget-")
        for prefix in dynamic:
            self.assertIn('"%s' % prefix, check, "harness leg prefix missing: " + prefix)
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            if marker.startswith(dynamic):
                continue
            self.assertIn('"%s"' % marker, check, "harness leg missing: " + marker)

    def test_repair_carries_general_tokens(self) -> None:
        """The production files carry the repair vocabulary."""
        for path, tokens in (
            (BIG_NAT_OPS, ("SHOW_SCRATCH_LIMB_CAP",)),
            (FOREIGN_PTR_OPS, ("resolveContents", "findContentsInN")),
            (UNSAFE_FFI, ("linkLeaf", "FFM_LINKER")),
        ):
            src = path.read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, src, "%s missing: %s" % (path.name, token))

    def test_repair_has_no_benchmark_special_cases(self) -> None:
        """Generality pin: no benchmark-helper name in the repaired files."""
        for path in (BIG_NAT_OPS, FOREIGN_PTR_OPS, UNSAFE_FFI):
            src = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, src, "%s hardcodes %s" % (path.name, token))

    def test_carrier_array_is_gone(self) -> None:
        """The per-call carrier array no longer exists on the install path."""
        src = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertNotIn("new Object[]", src, "carrier array still allocated")
        self.assertNotIn("Object[] resolveCell(", src, "old resolver still present")
        self.assertIn("SHOW_SCRATCH_LIMB_CAP = 72", BIG_NAT_OPS.read_text(encoding="utf-8"),
                      "rented window is not 72 limbs")

    def test_dispatchers_fit_freq_inline_size(self) -> None:
        """Regression pin: touched dispatchers fit the C2 inline budget.

        Parsed independently from the compiled class bytes (a second
        implementation beside the Java check's own parser).
        """
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: inline-budget pin deferred")
        bignat = {"decimalBytesBase", "decimalBytesTiny", "decimalBytesDC",
                  "finishDecimalBytes", "divPass2Chunks",
                  "decimalBytesFromMag", "decimalStringFromMag"}
        fptr = {"addConcFinalizer", "resolveContents", "findContentsInN"}
        ffi = {"linkLeaf", "linkIntToInt", "isUnsafeFastEligible",
               "preboundHandle", "addConcFinalizerFast"}
        with tempfile.TemporaryDirectory(prefix="p2rem-classes-") as tmp:
            classes = _build_checks(Path(tmp))
            got: dict[str, int] = {}
            got.update(_code_lengths(
                classes / "ghcjvm/rts/BigNatOps.class", set(bignat)))
            got.update(_code_lengths(
                classes / "ghcjvm/rts/ForeignPtrOps.class", set(fptr)))
            got.update(_code_lengths(
                classes / "ghcjvm/rts/UnsafeFfiFastPath.class", set(ffi)))
        want = bignat | fptr | ffi
        self.assertEqual(set(got), want, "dispatcher missing: %r" % (got,))
        for name in sorted(got):
            self.assertLessEqual(
                got[name], FREQ_INLINE_SIZE,
                "%s is %dB, over the %dB FreqInlineSize budget"
                % (name, got[name], FREQ_INLINE_SIZE))

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the harness: %r" % (findings,))


class JavaP2Remediation(unittest.TestCase):
    def test_java_check_runs_green(self) -> None:
        """Live run of P2BignumFfiRemediationCheck; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: P2 run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="p2rem-run-") as tmp:
            classes = _build_checks(Path(tmp))
            proc = _run_check(
                classes, "ghcjvm.rts.P2BignumFfiRemediationCheck", native_access=True)
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        lines = set(proc.stdout.splitlines())
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, lines, "missing leg marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, "a leg failed:\n" + proc.stdout[-4000:])
        self.assertIn("p2-bignum-ffi-remediation-cases ", proc.stdout)

    def test_retained_checks_stay_green(self) -> None:
        """The pre-existing harnesses cover the refactored code live."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: retained run deferred")
        with tempfile.TemporaryDirectory(prefix="p2rem-retained-") as tmp:
            classes = _build_checks(Path(tmp))
            for main, native_access in (
                ("ghcjvm.rts.P2BignumArithShowPerfCheck", False),
                ("ghcjvm.rts.Wave42UnsafeFfiFastPathCheck", True),
                ("ghcjvm.rts.Wave34AXMutVarCasAndForeignPtrFinalizeCheck", False),
            ):
                with self.subTest(check=main):
                    proc = _run_check(classes, main, native_access=native_access)
                    self.assertEqual(proc.returncode, 0,
                                     "%s failed:\n%s\n%s" % (
                                         main, proc.stderr[-2000:], proc.stdout[-4000:]))
                    self.assertNotIn("FAIL ", proc.stdout,
                                     "%s has a failing leg:\n%s" % (main, proc.stdout[-4000:]))


class NativeOracleParity(unittest.TestCase):
    def test_arith_matches_native_oracle_two_bases(self) -> None:
        """INV-TEST-004: same-source .hs arith stdout equals the Python mirror."""
        if not _ghc_runs():
            self.skipTest("no working ghc on PATH: native parity deferred to a GHC gate")
        with tempfile.TemporaryDirectory(prefix="p2rem-native-bn-") as tmp:
            binary = _build_native(Path(tmp), "bn", [str(BN_MAIN), str(HARNESS_HS)])
            for base in (0, 7):
                with self.subTest(base=base):
                    rows = _native_rows(binary, [
                        "--variant", "arith", "--bits", "4096", "--rounds", "32",
                        "--seed", str(base), "--warmup", "0", "--iterations", "2"])
                    self.assertEqual(len(rows), 2, "expected 2 seed rows")
                    for i, (seed_out, result) in enumerate(rows):
                        seed = _seed_for(base, i)
                        self.assertEqual(seed_out, seed, "native seed schedule drifted")
                        self.assertEqual(result, _arith_kernel(4096, 32, seed) % 2147483647,
                                         "native arith stdout mismatch at seed %d" % seed)

    def test_show_matches_native_oracle_two_bases(self) -> None:
        """INV-TEST-004: same-source .hs show folds equal the Python mirror."""
        if not _ghc_runs():
            self.skipTest("no working ghc on PATH: native parity deferred to a GHC gate")
        with tempfile.TemporaryDirectory(prefix="p2rem-native-show-") as tmp:
            binary = _build_native(Path(tmp), "bn", [str(BN_MAIN), str(HARNESS_HS)])
            for base in (0, 7):
                with self.subTest(base=base):
                    rows = _native_rows(binary, [
                        "--variant", "show", "--bits", "4096", "--rounds", "32",
                        "--seed", str(base), "--warmup", "0", "--iterations", "2"])
                    self.assertEqual(len(rows), 2, "expected 2 seed rows")
                    for i, (seed_out, result) in enumerate(rows):
                        seed = _seed_for(base, i)
                        self.assertEqual(seed_out, seed, "native seed schedule drifted")
                        self.assertEqual(result, _show_fold(4096, seed),
                                         "native show fold mismatch at seed %d" % seed)

    def test_ffi_variants_match_native_oracle_two_bases(self) -> None:
        """INV-TEST-004: same-source .hs FFI cells equal the Python mirror."""
        if not _ghc_runs():
            self.skipTest("no working ghc on PATH: native parity deferred to a GHC gate")
        with tempfile.TemporaryDirectory(prefix="p2rem-native-ffi-") as tmp:
            binary = _build_native(
                Path(tmp), "ff", [str(FFI_MAIN), str(HARNESS_HS), str(FFI_HELPER_C)])
            for base in (0, 7):
                for variant in ("unsafe-downcall", "safe-downcall",
                                "foreignptr-finalize", "callback"):
                    with self.subTest(base=base, variant=variant):
                        rows = _native_rows(binary, [
                            "--variant", variant, "--calls", "1000",
                            "--seed", str(base), "--warmup", "0", "--iterations", "2"])
                        self.assertEqual(len(rows), 2, "expected 2 seed rows")
                        for i, (seed_out, result) in enumerate(rows):
                            seed = _seed_for(base, i)
                            self.assertEqual(seed_out, seed, "seed schedule drifted")
                            if variant == "callback":
                                want = _callback_sum(seed, 1000)
                            elif variant == "foreignptr-finalize":
                                want = _downcall_sum(seed, 1000) + seed
                            else:
                                want = _downcall_sum(seed, 1000)
                            self.assertEqual(result, want,
                                             "native %s mismatch at seed %d" % (variant, seed))

    def test_safe_and_unsafe_oracles_agree(self) -> None:
        """The two downcall oracles apply the identical unsigned transform."""
        if not _ghc_runs():
            self.skipTest("no working ghc on PATH: native parity deferred to a GHC gate")
        with tempfile.TemporaryDirectory(prefix="p2rem-native-su-") as tmp:
            binary = _build_native(
                Path(tmp), "ff", [str(FFI_MAIN), str(HARNESS_HS), str(FFI_HELPER_C)])
            args = ["--calls", "1000", "--seed", "0", "--warmup", "0", "--iterations", "2"]
            unsafe_rows = _native_rows(binary, ["--variant", "unsafe-downcall"] + args)
            safe_rows = _native_rows(binary, ["--variant", "safe-downcall"] + args)
            self.assertEqual(unsafe_rows, safe_rows, "safe/unsafe oracle rows diverge")


if __name__ == "__main__":
    unittest.main()
