# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for general drop/iterate fusion (word-bitops lane).

Defect: ``332b6fdb6`` replaced ``tail (iterate nextWord ...)`` with
``drop 1 (iterate nextWord ...)`` in the canonical tier-2 word-bitops
kernel. GHC ``-O1`` no longer emits the case-peel that ``stream-fold``
recognized; it emits ``case iterate ... of { default -> case
$wunsafeDrop[Main] 1# scrut of { default -> $wunsafeTake ww scrut } }``
with the take count-case floated outside the iterate case.
``StreamFoldFusionPass.matchTakeTailIterate`` refused that shape, so the
kernel fell back to boxed lazy list allocation.

The owning lane generalized the matcher (``matchTakeDropIterate`` plus a
shared ``buildDropSkipLoop`` advancing the unboxed stream state by
``max 0 k`` steps before the take fold loop); this triad pins the fixed
contract:

* regression: the introducing commit for the ``drop 1 (iterate``
  marker and its parent (resolved via ``git log -S``, never bare
  ``HEAD``), the ``$wunsafeDrop`` interposition in the current kernel
  JSTG, ``>= 2`` fused loops plus the shared skip loop post-opt, and the
  fix marker present in the tree but absent in the fix commit's parent
  (``git log -S matchTakeDropIterate`` falling back to ``HEAD`` when the
  fix is uncommitted);
* positive (``+``): the committed ``DropIterateFusionCheck`` evaluates
  ``drop 0`` / ``drop (-3)`` / ``drop 1`` / ``drop 5`` / runtime-``k``
  / finite-list short-stop ``drop 10 [1,2,3]`` / lazy-error skip
  synthetics pre/post opt with closed-form values, the real kernel
  agrees pre/post on small configs (canonical plus literal ``5`` /
  ``0`` / ``-3`` / ``1000000``, take-count-reuse, and floated-count
  variants) with values cross-checked here against an independent
  integer oracle, and the real-kernel values are byte-identical to
  native GHC 9.14 output for the harness-reachable configs;
* negative (``-``): drop without a bounding take refuses
  ``stream-fold`` with zero rewrites, and every negative leg keeps
  evaluating the reference path (fail-closed, no hang).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FOLDSHOW = ROOT / "jvm/compiler/src/ghcjvm/compiler/FoldShowLowering.java"
LISTINTR = ROOT / "jvm/compiler/src/ghcjvm/compiler/ListIntrinsic.java"
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/DropIterateFusionCheck.java"
KERNEL = ROOT / "benchmarks/suite/tier2/word-bitops/Main.hs"
FRONTEND = Path(
    os.environ.get("GHC_JVM_FRONTEND")
    or str(ROOT / ".build/frontend/bin/ghc-jvm-frontend"))
NATIVE_GHC = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")

# Marker introduced by the regressing commit; the triad resolves the
# pre-change parent through `git log -S` (never bare HEAD:).
DROP_MARKER = "drop 1 (iterate"
TAIL_MARKER = "tail (iterate"

# Marker introduced by the owning lane's fix; the parent leg resolves the
# fix commit through `git log -S` (falling back to HEAD when uncommitted).
FIX_MARKER = "matchTakeDropIterate"

# Workload ids that must never shape the covered compiler code
# (INV-QUAL-006: zero benchmark special-casing). Comments are stripped
# before scanning; only code literals count.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
    "word-bitops",
    "word_bitops",
    "bignum",
    "collatz",
    "nqueens",
    "thunk-rbtree",
)

# Regression markers the Java check must print.
REGRESSION_MARKERS = (
    "drop.regression-drop-interposition-present",
    "drop.fused-direct-and-wrapper-present",
    "drop.skip-loop-present",
    "drop.fused-loop-structure",
    "drop.fix-marker-present",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "drop.synth-k1-value",
    "drop.synth-k5-value",
    "drop.synth-k0-keeps-all",
    "drop.synth-kneg-keeps-all",
    "drop.synth-runtime-k-value",
    "drop.synth-shortstop-empty",
    "drop.synth-shortstop-partial",
    "drop.synth-lazyskip-value",
    "drop.synth-takezero-value",
    "drop.exec-identical-canonical-direct-words20000-seed42",
    "drop.exec-identical-canonical-wrapper-words20000-seed42",
    "drop.variant-lit5-fused",
    "drop.variant-lit5-skip",
    "drop.variant-lit5-done",
    "drop.variant-lit0-fused",
    "drop.variant-litneg3-fused",
    "drop.variant-litbig-fused",
    "drop.variant-reuseww-fused",
    "drop.variant-floated-fused",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "drop.refuse-infinite-drop-no-take",
    "drop.synth-lazyskip-opt-value",
    "drop.synth-takezero-opt-value",
)

# Drop counts per exec tag for the independent oracle (canonical plus the
# fused rewritten variants; reuseww/floated share the take count).
TAG_DROP_K = {
    "canonical": 1,
    "lit5": 5,
    "lit0": 0,
    "litneg3": -3,
    "litbig": 100000,
    "reuseww": None,  # drop count == take count
    "floated": None,  # drop count == take count
}

# Native-vs-JAR parity configs (harness seeds are always >= 1).
NATIVE_CONFIGS = (
    ("direct", 20000, 42),
    ("wrapper", 20000, 42),
    ("direct", 20000, 7),
    ("wrapper", 20000, 7),
    ("direct", 1, 7),
    ("direct", 100, 42),
)

# Independent integer oracle for the word-bitops kernel (mirrors Main.hs
# with exact Word64/Int64 wrap semantics; both variants agree by value).
M64 = (1 << 64) - 1


def _to_signed(v: int) -> int:
    v &= M64
    return v - (1 << 64) if v >= (1 << 63) else v


def _next_word(x: int) -> int:
    return (6364136223846793005 * x + 1442695040888963407) & M64


def _mix_word(w: int) -> int:
    w &= M64
    pop = bin(w).count("1")
    clz = 64 - w.bit_length() if w else 64
    ctz = 64 if w == 0 else ((w & -w).bit_length() - 1)
    swapped = _to_signed(int.from_bytes(w.to_bytes(8, "little"), "big"))
    narrow = (w & 0xFF) + (w & 0xFFFF)
    wide = (w & 0xFFFFFFFF) % 1000003
    return _to_signed(pop + clz + ctz + swapped + narrow + wide)


def kernel_oracle(count: int, seed: int, drop_k: int = 1) -> int:
    # gen = take count (drop drop_k (iterate nextWord seed)): the dropped
    # stream starts at nextWord^drop_k(seed), so append before advancing.
    x = seed & M64
    for _ in range(max(drop_k, 0)):
        x = _next_word(x)
    gen = []
    for _ in range(max(count, 0)):
        gen.append(x)
        x = _next_word(x)
    acc = 0
    for w in [0, M64, 0] + gen:
        acc = (acc + _mix_word(w)) & M64
    return _to_signed(acc)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _marker_commit(marker: str) -> str:
    """Oldest commit whose diff changes the marker occurrence count.

    Note: the literal ``git log -n 1 --reverse`` form yields no output
    with pickaxe on this history, so the cap is applied in Python
    instead (same oldest-match semantics).
    """
    out = subprocess.run(
        ["git", "log", "--reverse", "--format=%H", "-S", marker, "--",
         "benchmarks/suite/tier2/word-bitops/Main.hs"],
        cwd=str(ROOT), capture_output=True, text=True, check=True)
    rev = out.stdout.strip().splitlines()
    if not rev:
        raise unittest.SkipTest("marker commit not found: " + marker)
    return rev[0]


def _marker_parent(marker: str) -> str:
    """Parent of the marker-introducing commit; HEAD when uncommitted."""
    probe = subprocess.run(
        ["git", "status", "--porcelain", "--", "benchmarks/suite/tier2/word-bitops/Main.hs"],
        cwd=str(ROOT), capture_output=True, text=True, check=True)
    if probe.stdout.strip():
        out = subprocess.run(["git", "rev-parse", "HEAD"],
                             cwd=str(ROOT), capture_output=True, text=True, check=True)
        return out.stdout.strip()
    rev = _marker_commit(marker)
    out = subprocess.run(["git", "log", "-n", "1", "--format=%P", rev],
                         cwd=str(ROOT), capture_output=True, text=True, check=True)
    parents = out.stdout.strip().split()
    if not parents:
        raise unittest.SkipTest("marker commit has no parent: " + rev)
    return parents[0]


def _fix_marker_commit() -> str | None:
    """Oldest commit introducing the fix marker, or None when uncommitted."""
    out = subprocess.run(
        ["git", "log", "--reverse", "--format=%H", "-S", FIX_MARKER, "--",
         "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java"],
        cwd=str(ROOT), capture_output=True, text=True, check=True)
    rev = out.stdout.strip().splitlines()
    return rev[0] if rev else None


def _fix_marker_parent() -> str:
    """Parent of the fix commit; HEAD when the fix is uncommitted."""
    rev = _fix_marker_commit()
    if rev is None:
        out = subprocess.run(["git", "rev-parse", "HEAD"],
                             cwd=str(ROOT), capture_output=True, text=True, check=True)
        return out.stdout.strip()
    out = subprocess.run(["git", "log", "-n", "1", "--format=%P", rev],
                         cwd=str(ROOT), capture_output=True, text=True, check=True)
    parents = out.stdout.strip().split()
    if not parents:
        raise unittest.SkipTest("fix commit has no parent: " + rev)
    return parents[0]


def _added_code_lines(parent: str) -> list[str]:
    """Added (``+``) lines of the pass diff since the parent, comments cut."""
    out = subprocess.run(
        ["git", "diff", parent, "--",
         "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java"],
        cwd=str(ROOT), capture_output=True, text=True, check=True)
    added = [line[1:] for line in out.stdout.splitlines()
             if line.startswith("+") and not line.startswith("+++")]
    return _code_without_comments("\n".join(added)).lower().splitlines()


class DropFusionFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The covered compiler files and the committed check are in place."""
        for path in (FOLDSHOW, LISTINTR, CHECK, KERNEL):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006: no workload id shapes the covered compiler code."""
        for path in (FOLDSHOW, LISTINTR):
            code = _code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token.lower(), code,
                                 "%s special-cases workload %r"
                                 % (path.name, token))

    def test_no_benchmark_special_casing_in_fix_diff(self) -> None:
        """INV-QUAL-006: the fix diff itself adds no workload id."""
        parent = _fix_marker_parent()
        for line in _added_code_lines(parent):
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token.lower(), line,
                                 "fix diff special-cases workload %r" % token)

    def test_regression_introducing_commit(self) -> None:
        """The drop marker commit replaced the tail marker (pre-change parent)."""
        rev = _marker_commit(DROP_MARKER)
        parent = _marker_parent(DROP_MARKER)
        self.assertNotEqual(rev, parent, "marker commit must have a parent")
        cur = KERNEL.read_text(encoding="utf-8")
        self.assertIn(DROP_MARKER, cur, "current kernel lost the drop marker")
        old = subprocess.run(["git", "show", "%s:benchmarks/suite/tier2/word-bitops/Main.hs" % parent],
                             cwd=str(ROOT), capture_output=True, text=True, check=True).stdout
        self.assertIn(TAIL_MARKER, old, "parent kernel lacks the tail marker")
        self.assertNotIn(DROP_MARKER, old, "parent kernel already has the drop marker")

    def test_fix_marker_present_and_absent_in_parent(self) -> None:
        """The fix marker is new: present in tree, absent in the fix parent."""
        self.assertIn(FIX_MARKER, PASS.read_text(encoding="utf-8"),
                      "fix marker missing from the pass")
        parent = _fix_marker_parent()
        rel = "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java"
        old = subprocess.run(["git", "show", "%s:%s" % (parent, rel)],
                             cwd=str(ROOT), capture_output=True, text=True, check=True).stdout
        self.assertNotIn(FIX_MARKER, old,
                         "fix parent already contains the matcher")

    def test_regression_defect_signature(self) -> None:
        """Current kernel JSTG carries the $wunsafeDrop interposition."""
        if not (FRONTEND.is_file() and _is_executable(FRONTEND)):
            raise unittest.SkipTest("ghc-jvm-frontend absent")
        import tempfile
        with tempfile.TemporaryDirectory(prefix="drop-triad-") as tmp:
            for src in ("benchmarks/suite/tier2/word-bitops/Main.hs",
                        "benchmarks/harness/BenchmarkHarness.hs"):
                shutil.copy(str(ROOT / src), tmp)
            cmd = [str(FRONTEND), "--jstg-out", tmp, "-O1", "-fdicts-strict",
                   "-fspec-constr", "-flate-dmd-anal", "-funbox-small-strict-fields",
                   tmp + "/Main.hs", tmp + "/BenchmarkHarness.hs"]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, "frontend failed:\n" + proc.stderr[-2000:])
            raw = Path(tmp, "Main.jstg.json").read_text(encoding="utf-8")
            self.assertIn('"$wunsafeDrop"', raw,
                          "drop interposition absent from kernel JSTG")

    def test_check_covers_triad_legs(self) -> None:
        """The committed check covers the triad legs plus the fusion proof."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in ("realKernelShape", "syntheticUnits", "dropDocLit", "dropDocNeg",
                    "dropDocRuntime", "dropDocFinite", "dropDocLoop", "dropDocNoTake",
                    "dropDocTakeZero", "withDropBenchBinds", "benchDropDirect",
                    "drop.fused-direct-and-wrapper-present", "drop.skip-loop-present",
                    "dropVariantLegs", "dropLitVariant", "dropReuseWwVariant",
                    "dropFloatedVariant", "fusedLoopStructure", "countSkipLoops",
                    "passHasDropMatcher", "HANDOFF"):
            self.assertIn(leg, text, "check leg missing: " + leg)


def _is_executable(path: Path) -> bool:
    return os.access(str(path), os.X_OK)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "DropIterateFusionCheck.class")
    if probe.is_file():
        return test_classes
    return None


_CHECK_PROC: subprocess.CompletedProcess | None = None


def _run_check() -> subprocess.CompletedProcess:
    # -Xmx4g: the check links full program jars (boot archive manifests);
    # -Xmx1g OOMs in Linker.ingestManifest on a loaded host.
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "compiler-test"))
    cmd = [shutil.which("java"), "-Xmx4g", "-XX:ActiveProcessorCount=4",
           "-cp", cp, "ghcjvm.compiler.DropIterateFusionCheck"]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=1500)


def _check_output() -> subprocess.CompletedProcess:
    """Run the Java check once per session and share its output."""
    global _CHECK_PROC
    if _CHECK_PROC is None:
        _CHECK_PROC = _run_check()
    return _CHECK_PROC


class JavaDropFusionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _check_output()

    def test_positive_fusion_contract_operational(self) -> None:
        """General drop boundaries evaluate exactly pre/post opt."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "DropIterateFusionCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL drop.", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Refusal and laziness legs fail closed with zero rewrites."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)

    def test_real_kernel_matches_independent_oracle(self) -> None:
        """Real-kernel pre/post sums equal the independent integer oracle."""
        got: list[tuple[str, str, int, int, int]] = []
        for line in self.proc.stdout.splitlines():
            m = re.match(
                r"info drop\.exec-([a-z0-9]+)-(direct|wrapper)-words(\d+)-seed(-?\d+)=(-?\d+)", line)
            if m:
                got.append((m.group(1), m.group(2), int(m.group(3)),
                            int(m.group(4)), int(m.group(5))))
        self.assertTrue(got, "no exec evidence lines in check output")
        for tag, variant, count, seed, value in got:
            drop_k = TAG_DROP_K[tag]
            if drop_k is None:
                drop_k = count
            self.assertEqual(value, kernel_oracle(count, seed, drop_k),
                             "oracle mismatch for %s %s words%d seed%d"
                             % (tag, variant, count, seed))


_NATIVE_BIN: Path | None = None


def _native_binary() -> Path:
    """Native word-bitops binary from the pinned GHC 9.14 oracle (cached)."""
    global _NATIVE_BIN
    if _NATIVE_BIN is not None and _NATIVE_BIN.is_file():
        return _NATIVE_BIN
    if not NATIVE_GHC.is_file():
        raise unittest.SkipTest("native oracle GHC absent: " + str(NATIVE_GHC))
    import tempfile
    tmp = tempfile.mkdtemp(prefix="drop-native-")
    for src in ("benchmarks/suite/tier2/word-bitops/Main.hs",
                "benchmarks/harness/BenchmarkHarness.hs"):
        shutil.copy(str(ROOT / src), tmp)
    out = Path(tmp, "native-word-bitops")
    env = dict(os.environ)
    try:
        env["SDKROOT"] = subprocess.run(
            ["xcrun", "--show-sdk-path"], capture_output=True, text=True,
            check=True).stdout.strip()
    except Exception:
        pass
    cmd = [str(NATIVE_GHC), "--make", "-j2", "-O1", "-o", str(out),
           tmp + "/Main.hs", tmp + "/BenchmarkHarness.hs"]
    proc = subprocess.run(cmd, cwd=tmp, capture_output=True, text=True,
                          timeout=600, env=env)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "native build failed:\n" + proc.stderr[-2000:])
    _NATIVE_BIN = out
    return out


def _native_result(binary: Path, variant: str, words: int, seed: int,
                   metrics_out: str | None = None) -> tuple[int, str]:
    """Run one harness config; return (result, full stdout)."""
    cmd = [str(binary), "--warmup", "0", "--iterations", "1",
           "--seed", str(seed - 1), "--words", str(words),
           "--variant", variant]
    if metrics_out is not None:
        cmd += ["--metrics-out", metrics_out]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "native run failed:\n" + proc.stderr[-2000:])
    for line in proc.stdout.splitlines():
        m = re.match(r"(-?\d+) (-?\d+)$", line.strip())
        if m and int(m.group(1)) == seed:
            return int(m.group(2)), proc.stdout
    raise AssertionError("no result line for seed %d:\n%s" % (seed, proc.stdout))


class NativeParityWordBitops(unittest.TestCase):
    """Byte-identical parity vs native GHC 9.14 on harness configs."""

    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _check_output()
        cls.binary = _native_binary()
        cls.jar_values: dict[tuple[str, int, int], int] = {}
        for line in cls.proc.stdout.splitlines():
            m = re.match(
                r"info drop\.exec-canonical-(direct|wrapper)-words(\d+)-seed(-?\d+)=(-?\d+)",
                line)
            if m:
                cls.jar_values[(m.group(1), int(m.group(2)), int(m.group(3)))] = int(
                    m.group(4))

    def test_native_matches_oracle_and_jar(self) -> None:
        """Each native result equals the oracle and the fused JAR value."""
        for variant, words, seed in NATIVE_CONFIGS:
            with self.subTest(variant=variant, words=words, seed=seed):
                native, _ = _native_result(self.binary, variant, words, seed)
                self.assertEqual(native, kernel_oracle(words, seed),
                                 "native/oracle mismatch")
                jar = self.jar_values.get((variant, words, seed))
                self.assertIsNotNone(jar, "no JAR evidence for config")
                self.assertEqual(native, jar, "native/JAR mismatch")

    def test_native_canonical_timing_info(self) -> None:
        """Report (not gate) the native wall time at the canonical size."""
        import tempfile
        import time
        with tempfile.TemporaryDirectory(prefix="drop-native-time-") as tmp:
            metrics = tmp + "/metrics.txt"
            start = time.perf_counter()
            _, stdout = _native_result(self.binary, "direct", 1000000, 42,
                                       metrics_out=metrics)
            wall = time.perf_counter() - start
        print("info native.words1000000-direct wall_s=%.3f" % wall)
        self.assertIn("checksum", stdout, "native run printed no checksum")
        try:
            sidecar = Path(metrics).read_text(encoding="utf-8")
            print("info native.sidecar-first=" + sidecar.splitlines()[0])
        except OSError:
            pass


class PortableBuildPathTriad(unittest.TestCase):
    """INV-QUAL-007 guard: DropIterateFusionCheck & triad resolve relative/.env paths."""

    def test_no_hardcoded_local_home_paths(self) -> None:
        forbidden = ("/" + "Users/", "/" + "home/")
        for path in (CHECK, Path(__file__)):
            text = path.read_text(encoding="utf-8")
            for prefix in forbidden:
                self.assertNotIn(prefix, text, f"hardcoded home path in {path}")

    def test_frontend_resolution_supports_env_and_relative_fallback(self) -> None:
        java_src = CHECK.read_text(encoding="utf-8")
        self.assertIn('resolveRepoBuildPath(\n        "GHC_JVM_FRONTEND", ".build/frontend/bin/ghc-jvm-frontend")', java_src)
        self.assertIn('".build/boot-archive/docs"', java_src)
        self.assertIn('".build/testsuite-closure"', java_src)
        self.assertIn('".build/boot-archive/boot-archive.jar"', java_src)
        self.assertIn("GHC_JVM_FRONTEND", Path(__file__).read_text(encoding="utf-8"))



if __name__ == "__main__":
    unittest.main()
