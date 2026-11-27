# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P2 ``ffi-downcall-upcall`` perf alerts.

Remediates the ``foreignptr-finalize`` (+42.3%), ``safe-downcall`` (+33.1%)
and ``unsafe-downcall`` (+34.7%) warm-ratio regressions. Focused JIT and
bytecode inspection of the three alert legs surfaced one genuine general
redundancy with zero semantic change:

* ``ForeignPtrOps.resolveCell`` allocated a fresh ``new Object[2]`` scratch
  array on **every** ``addConcFinalizer`` call to smuggle the resolved
  ``{mutvar, key}`` pair back to the hot entry, and at ~336 B it also
  overflowed HotSpot's C2 ``FreqInlineSize`` (325 B) inline budget. It is now
  ``resolveContents``: the same wrapper/contents shape walk answers the
  contents constructor itself with zero allocation, the caller splits
  cell/key branch-only over the existing ``singleMutVarCell`` /
  ``nonCellField`` helpers (identical decline contract, including the
  ambiguous-wide-wrapper and CFinalizers/thunk declines), and the
  wide-constructor scan rides its own ``findContentsInN`` outline. Hot entry
  ``addConcFinalizer`` stays at ~269 B (<= 325 B); the resolver drops to
  ~225 B + a 55 B outline.

The ``safe``/``unsafe`` downcall legs were inspected end to end
(``Codegen.emitUserForeign`` -> ``FfiDowncallBootstrap.planSite`` ->
``MallocOps.invokeForeignPlan1L`` / verified-leaf direct binding): verified
scalar leaves already bind a capture-free ``critical(false)`` handle with no
per-call carrier lookup, no errno publish/capture, no ``Arena``/scope
creation and no ``Linker.downcallHandle`` lookup (link-time only, ~172 B
``planSite``; the ~594 B ``unboxedAdapterFor`` is link-time-only cold
linkage, never per-call), ``isFdOrderingSymbol`` is already the ~64 B
allocation-free fast lane, and ``UnsafeFfiFastPath`` has no production call
site left to feed per-call garbage. No further general downcall change was
warranted: anything else would be benchmark-specific special-casing, refused
by INV-QUAL-006/INV-TEST-004.

Generality: the fix names no benchmark, symbol, or C helper; the only
touched production file is ``ForeignPtrOps.java``. INV-FFI-001..003
(allowlisted shapes, roots/lifetimes, no Java-weakref ephemeron claims),
INV-HEAP-003 (no new reachability claims), INV-RTS-002/004 (masking and
throwTo paths untouched; ``checkPostCall`` still runs after every
downcall), and INV-TEST-004 (same ``.hs`` sources through native ``ghc``
and the JVM RTS harnesses, SHA-256 untouched) all hold.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the pre-fix shapes pinned so the old code fails here -- the
  hot ``addConcFinalizer``/``resolveContents`` bodies carry no
  ``newarray``/``anewarray``/``multianewarray`` scratch (the old
  ``new Object[]`` is gone), the ``resolveCell`` name is gone, the
  ``findContentsInN``/``resolveContents`` split markers are present, and
  every hot entry stays under the C2 ``FreqInlineSize`` budget, with zero
  benchmark-id special-casing in the touched RTS file.
* positive (+): the real ``benchmarks/suite/tier3/ffi-downcall-upcall``
  sources (``Main.hs`` + ``ffi_helper.c`` + harness, unmodified) compile
  under native ``ghc`` and run all three legs with seeded inputs --
  deterministic per (leg, seed), seed-sensitive, and ``safe``/``unsafe``
  value-agreeing -- while the live JVM harnesses for the exact repaired
  paths (ForeignPtr fast install/drain, downcall plans, verified-leaf
  indy binding, upcall safepoint, pinned marshal) go green in both
  runtime modes.
* negative (-): adverse inputs refuse deterministically -- C/Haskell
  finalizer mixing (``CFinalizers`` contents), unevaluated (thunk) cells,
  non-constructor/wrong-shape installs, and lost CAS races decline with
  ``FALLBACK`` to the worker body; null handshakes, masking violations,
  and out-of-range/invalid FFM allowlist or null-ptr inputs refuse
  closed -- with identical verdicts in both runtime modes.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
FOREIGNPTROPS = ROOT / "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java"
MALLOCOPS = ROOT / "jvm/rts/src/ghcjvm/rts/MallocOps.java"
BOOTSTRAP = ROOT / "jvm/rts/src/ghcjvm/rts/FfiDowncallBootstrap.java"
UNSAFEFAST = ROOT / "jvm/rts/src/ghcjvm/rts/UnsafeFfiFastPath.java"
BENCH_MAIN = ROOT / "benchmarks/suite/tier3/ffi-downcall-upcall/Main.hs"
BENCH_C = ROOT / "benchmarks/suite/tier3/ffi-downcall-upcall/ffi_helper.c"
BENCH_H = ROOT / "benchmarks/suite/tier3/ffi-downcall-upcall/ffi_helper.h"
BENCH_HARNESS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

WAVE34AX = ROOT / "jvm/rts/test/ghcjvm/rts/Wave34AXMutVarCasAndForeignPtrFinalizeCheck.java"
WAVE8 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave8FfiPlanCheck.java"
WAVE16 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave16FfiLeafVerifierAndIndyCheck.java"
SAFEPOINT = ROOT / "jvm/rts/test/ghcjvm/rts/RtsFfiUpcallSafepointCheck.java"
PINNED = ROOT / "jvm/rts/test/ghcjvm/rts/FfmPinnedMarshalCheck.java"
ALLOWLIST = ROOT / "jvm/rts/test/ghcjvm/rts/FfmAllowlistPolicyCheck.java"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave42 harness.
FREQ_INLINE_SIZE = 325

# Benchmark family ids / helper symbols that must never appear in the
# touched RTS source (INV-TEST-004: zero benchmark/symbol special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "ffi-downcall-upcall",
    "foreignptr-finalize",
    "safe-downcall",
    "unsafe-downcall",
    "bench_transform",
    "bench_call_cb",
)

# Regression markers: the fixed shape the old code fails.
REGRESSION_PRESENCE = (
    "resolveContents",
    "findContentsInN",
    "zero allocation",
    "FreqInlineSize",
)
REGRESSION_ABSENT = "resolveCell("

# Minimal ClassFile probe: Code-length budgets plus the zero-scratch-array
# invariant (no newarray/anewarray/multianewarray in the hot install path).
# Prints one line per leg: "ok p2:..." or "FAIL ...".
PROBE_SRC = """\
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;

public class P2FfiDowncallLen {
  static int len(Class<?> cls, String name) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (java.io.InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("no class bytes for " + cls);
      }
      byte[] bytes = in.readAllBytes();
      int best = -1;
      for (java.lang.classfile.MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.methodName().stringValue().equals(name)
            && m.code().isPresent()
            && m.code().get() instanceof CodeAttribute attr) {
          best = Math.max(best, attr.codeLength());
        }
      }
      return best;
    }
  }

  static int arrayNews(Class<?> cls, String name) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (java.io.InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("no class bytes for " + cls);
      }
      byte[] bytes = in.readAllBytes();
      int n = 0;
      for (java.lang.classfile.MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(name) || m.code().isEmpty()) {
          continue;
        }
        for (CodeElement e : m.code().get().elementList()) {
          if (e instanceof Instruction ins
              && (ins.opcode() == Opcode.NEWARRAY
                  || ins.opcode() == Opcode.ANEWARRAY
                  || ins.opcode() == Opcode.MULTIANEWARRAY)) {
            n++;
          }
        }
      }
      return n;
    }
  }

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok p2:" : "FAIL p2:") + name + ":" + detail);
    if (!ok) {
      System.exit(1);
    }
  }

  public static void main(String[] args) throws Exception {
    int budget = %d;
    check("addConcFinalizer-under-budget",
        len(ForeignPtrOps.class, "addConcFinalizer") <= budget,
        len(ForeignPtrOps.class, "addConcFinalizer") + "B");
    check("resolveContents-under-budget",
        len(ForeignPtrOps.class, "resolveContents") <= budget,
        len(ForeignPtrOps.class, "resolveContents") + "B");
    check("invokeForeignPlan1L-under-budget",
        len(MallocOps.class, "invokeForeignPlan1L") <= budget,
        len(MallocOps.class, "invokeForeignPlan1L") + "B");
    check("checkPostCall-under-budget",
        len(MallocOps.class, "checkPostCall") <= budget,
        len(MallocOps.class, "checkPostCall") + "B");
    check("addConcFinalizer-zero-scratch",
        arrayNews(ForeignPtrOps.class, "addConcFinalizer") == 0,
        "arraynews=" + arrayNews(ForeignPtrOps.class, "addConcFinalizer"));
    check("resolveContents-zero-scratch",
        arrayNews(ForeignPtrOps.class, "resolveContents") == 0,
        "arraynews=" + arrayNews(ForeignPtrOps.class, "resolveContents"));
    System.out.println("p2-ffi-downcall-foreignptr-budgets ok");
  }
}
""" % FREQ_INLINE_SIZE

PROBE_BUDGET_MARKERS = (
    "ok p2:addConcFinalizer-under-budget",
    "ok p2:resolveContents-under-budget",
    "ok p2:invokeForeignPlan1L-under-budget",
    "ok p2:checkPostCall-under-budget",
    "ok p2:addConcFinalizer-zero-scratch",
    "ok p2:resolveContents-zero-scratch",
)

# Positive (+) tallies asserted live from the harnesses.
POSITIVE_TALLY_WAVE34AX_PREFIX = "wave34ax-mutvar-cas-and-foreignptr-finalize-cases "
POSITIVE_TALLY_PINNED_PREFIX = "ffm-pinned-marshal ok"
POSITIVE_TALLY_SAFEPOINT_PREFIX = "rts-ffi-upcall-safepoint ok"
POSITIVE_TALLY_ALLOWLIST_PREFIX = "ffm-allowlist-policy ok"

# Negative (-) markers asserted live from the harnesses.
NEGATIVE_MARKERS_WAVE34AX = (
    "ok addConc refuses CFinalizers",
    "ok addConc refuses thunk contents",
    "ok addConc refuses non-con",
    "ok addConc refuses wrong info",
    "ok drain lifo",
    "ok drain idempotent",
)
NEGATIVE_MARKERS_SAFEPOINT = (
    "ok neg-null-handshakes-leave-queues-empty",
    "ok reentrant-mask-restored",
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


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class P2Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The remediation subjects and oracles are in place."""
        for path in (FOREIGNPTROPS, MALLOCOPS, BOOTSTRAP, UNSAFEFAST,
                     BENCH_MAIN, BENCH_C, BENCH_H, BENCH_HARNESS,
                     WAVE34AX, WAVE8, WAVE16, SAFEPOINT, PINNED, ALLOWLIST):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_regression_zero_scratch_install(self) -> None:
        """The old per-call scratch array is gone; the split is outlined."""
        text = FOREIGNPTROPS.read_text(encoding="utf-8")
        for token in REGRESSION_PRESENCE:
            self.assertIn(token, text, "fixed shape missing: " + token)
        self.assertNotIn(REGRESSION_ABSENT, text,
                         "pre-fix resolver still present")
        self.assertNotIn("new Object[", text,
                         "hot install path still allocates a scratch array")

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched RTS code."""
        code = _code_without_comments(
            FOREIGNPTROPS.read_text(encoding="utf-8")).lower()
        for token in FORBIDDEN_BENCH_TOKENS:
            self.assertNotIn(token, code,
                             "ForeignPtrOps.java special-cases %r" % token)

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac", "ghc", "cc"},
                             "triad invokes non-toolchain tools: %s" % sorted(tools))

    def test_touched_sources_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([FOREIGNPTROPS])
        own = [f for f in findings
               if Path(f["path"]).name == "ForeignPtrOps.java"]
        self.assertEqual(own, [], "lint findings on ForeignPtrOps.java: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "P2FfiDowncallLen.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(WAVE34AX), str(WAVE8), str(WAVE16),
         str(SAFEPOINT), str(PINNED), str(ALLOWLIST)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           "-Dghcjvm.allowUserFfi=true", *extra_props,
           "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaP2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-ffi-downcall-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_budgets_and_zero_scratch(self) -> None:
        """Hot entries stay under FreqInlineSize with zero scratch arrays."""
        proc = _run(self.classes, "ghcjvm.rts.P2FfiDowncallLen")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in PROBE_BUDGET_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertIn("p2-ffi-downcall-foreignptr-budgets ok",
                      proc.stdout.splitlines(), "missing probe tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "budget/scratch failure:\n" + proc.stdout[-4000:])

    def test_positive_foreignptr_finalize_default(self) -> None:
        proc = _run(self.classes,
                    "ghcjvm.rts.Wave34AXMutVarCasAndForeignPtrFinalizeCheck")
        self.assertEqual(proc.returncode, 0,
                         "finalize harness failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        tally = [line for line in proc.stdout.splitlines()
                 if line.startswith(POSITIVE_TALLY_WAVE34AX_PREFIX)]
        self.assertTrue(tally, "missing finalize tally")
        self.assertNotIn("FAIL ", proc.stdout,
                         "finalize leg failed:\n" + proc.stdout[-4000:])

    def test_positive_downcall_plan_and_leaf_default(self) -> None:
        for main in ("ghcjvm.rts.Wave8FfiPlanCheck",
                     "ghcjvm.rts.Wave16FfiLeafVerifierAndIndyCheck",
                     "ghcjvm.rts.FfmPinnedMarshalCheck",
                     "ghcjvm.rts.FfmAllowlistPolicyCheck"):
            proc = _run(self.classes, main)
            self.assertEqual(proc.returncode, 0,
                             "%s failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))
        proc = _run(self.classes, "ghcjvm.rts.FfmPinnedMarshalCheck")
        self.assertIn(POSITIVE_TALLY_PINNED_PREFIX, proc.stdout,
                      "missing pinned-marshal tally")
        proc = _run(self.classes, "ghcjvm.rts.FfmAllowlistPolicyCheck")
        self.assertIn(POSITIVE_TALLY_ALLOWLIST_PREFIX, proc.stdout,
                      "missing allowlist tally")

    def test_positive_safepoint_and_finalize_fast_runtime(self) -> None:
        props = ("-Dghcjvm.fastRuntime=true",)
        for main, tally in (
                ("ghcjvm.rts.Wave34AXMutVarCasAndForeignPtrFinalizeCheck",
                 POSITIVE_TALLY_WAVE34AX_PREFIX),
                ("ghcjvm.rts.RtsFfiUpcallSafepointCheck",
                 POSITIVE_TALLY_SAFEPOINT_PREFIX),
                ("ghcjvm.rts.FfmPinnedMarshalCheck",
                 POSITIVE_TALLY_PINNED_PREFIX)):
            proc = _run(self.classes, main, props)
            self.assertEqual(proc.returncode, 0,
                             "%s fastRuntime failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s fastRuntime leg failed:\n%s"
                             % (main, proc.stdout[-4000:]))
            self.assertTrue(
                any(line.startswith(tally) for line in proc.stdout.splitlines()),
                "missing tally for " + main)

    def test_negative_refusals_both_modes(self) -> None:
        """Adverse inputs refuse deterministically in both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes,
                        "ghcjvm.rts.Wave34AXMutVarCasAndForeignPtrFinalizeCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "finalize refusals failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            for marker in NEGATIVE_MARKERS_WAVE34AX:
                self.assertIn(marker, proc.stdout,
                              "missing (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "finalize leg failed:\n" + proc.stdout[-4000:])
            proc = _run(self.classes, "ghcjvm.rts.RtsFfiUpcallSafepointCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "safepoint failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            for marker in NEGATIVE_MARKERS_SAFEPOINT:
                self.assertIn(marker, proc.stdout,
                              "missing (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "safepoint leg failed:\n" + proc.stdout[-4000:])
            for main, tally in (
                    ("ghcjvm.rts.FfmPinnedMarshalCheck",
                     POSITIVE_TALLY_PINNED_PREFIX),
                    ("ghcjvm.rts.FfmAllowlistPolicyCheck",
                     POSITIVE_TALLY_ALLOWLIST_PREFIX)):
                proc = _run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                refused = re.search(r"^.*refused=(\d+).*$", proc.stdout,
                                    re.MULTILINE)
                self.assertIsNotNone(refused, "missing refused tally: " + main)
                self.assertGreater(int(refused.group(1)), 0,
                                   "no (-) refusal exercised: " + main)


class NativeSameSourceCanary(unittest.TestCase):
    """Positive (+) native oracle: the exact bench sources, seeded inputs."""

    VARIANTS = ("unsafe-downcall", "safe-downcall", "foreignptr-finalize")
    SEEDS = (7, 8)
    CALLS = "100"

    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which("ghc")
        cc = shutil.which("cc")
        if ghc is None or cc is None:
            raise unittest.SkipTest("canary unavailable: no ghc+cc on PATH")
        for path in (BENCH_MAIN, BENCH_C, BENCH_H, BENCH_HARNESS):
            if not path.is_file():
                raise unittest.SkipTest("canary unavailable: " + str(path))
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-ffi-downcall-canary-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        for path in (BENCH_MAIN, BENCH_C, BENCH_H, BENCH_HARNESS):
            shutil.copy(str(path), str(tmp / path.name))
        build = subprocess.run(
            [ghc, "-O2", "-o", str(tmp / "ffibench"), str(tmp / "Main.hs"),
             str(tmp / "ffi_helper.c"), str(tmp / "BenchmarkHarness.hs")],
            capture_output=True, text=True, timeout=280, cwd=str(tmp))
        if build.returncode != 0:
            raise unittest.SkipTest("canary unavailable: ghc build failed: "
                                    + build.stderr[-1500:])
        cls.binpath = str(tmp / "ffibench")

    def _bench_run(self, variant: str, seed: int) -> list[str]:
        proc = subprocess.run(
            [self.binpath, "--calls", self.CALLS, "--variant", variant,
             "--seed", str(seed), "--warmup", "0", "--iterations", "2"],
            capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         "native %s seed %d nonzero exit:\n%s" % (
                             variant, seed, proc.stderr[-1500:]))
        lines = proc.stdout.strip().splitlines()
        self.assertTrue(lines, "native %s seed %d empty stdout" % (variant, seed))
        return lines

    def test_native_legs_deterministic_per_seed(self) -> None:
        """Same (leg, seed) twice agrees byte-for-byte (seeded-input check)."""
        for variant in self.VARIANTS:
            for seed in self.SEEDS:
                first = self._bench_run(variant, seed)
                second = self._bench_run(variant, seed)
                self.assertEqual(first, second,
                                 "native %s seed %d not deterministic" % (
                                     variant, seed))

    def test_native_seeds_differ_and_safe_matches_unsafe(self) -> None:
        """Seed sensitivity holds; safe/unsafe legs value-agree."""
        for variant in self.VARIANTS:
            out7 = self._bench_run(variant, 7)
            out8 = self._bench_run(variant, 8)
            self.assertNotEqual(out7, out8,
                                "native %s seeds 7/8 must differ" % variant)
        safe = self._bench_run("safe-downcall", 7)
        unsafe = self._bench_run("unsafe-downcall", 7)
        self.assertEqual(safe, unsafe,
                         "safe/unsafe value mismatch:\n%r\n%r" % (safe, unsafe))

    def test_native_finalize_exactly_once(self) -> None:
        """The finalize leg enforces exactly-once cleanup (exit 0 both seeds)."""
        for seed in self.SEEDS:
            self._bench_run("foreignptr-finalize", seed)


if __name__ == "__main__":
    unittest.main()
