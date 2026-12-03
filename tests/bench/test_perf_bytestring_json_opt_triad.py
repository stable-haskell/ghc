# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(bytestring-json-opt) P0 (bytestring-builder-binary / json-parse-render).

What changed (behavior-preserving, 100% general-purpose, INV-QUAL-006):

* ``jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java``: the two
  zero-length empty-copy probes (the PURE null-token
  ``copyAddrToByteArray#`` fast path taken per empty bytestring chunk, and
  the zero-length STATIC validation probe) share one zero-length segment
  (``Note [Empty-copy probe segment]``) instead of wrapping a fresh
  ``byte[0]`` plus a fresh ``MemorySegment`` per call. Every refusal
  (frozen, bounds, lifted-cell, closed, wrong carrier) fires before the
  segment is touched, and the segment itself is never read, so behavior is
  identical; per-probe allocation drops to (amortized) zero.
* No compiler pass changes: ``CharBuilderSinkPass`` (44 rewrites on the
  JSON renderer, 77 on the JSON library, 11 principled refusals on the
  bytestring driver) and ``CountedArrayLoopPass`` (zero matches: the hot
  bytestring ``Addr`` gather loops step an affine-derived index under a
  double bound, which the current head parser does not cover) are pinned
  by firing floors so the P0 gains cannot silently regress. The affine
  gap is a documented follow-up, not a silent miss.

INV-QUAL-007 triad mapping (all legs live in this module plus the probes):

* regression: the ``Note [Empty-copy probe segment]`` pin plus its
  ``See Note`` links, the seven-file scope freeze (only lane-owned files
  plus the two new checks may change; the sibling-owned passes, RTS
  core files, and ``benchmarks/suite`` are forbidden), the
  no-benchmark-literal scan, the no-new-flag scan, and the non-vacuity
  leg (the pre-fix allocation shape provably exceeds the new bound).
* positive (+): live probes -- the committed
  ``ByteArrayEmptyProbeCheck`` runs green under ``-Xverify:all`` in both
  default and ``-Xint`` + user-FFI/counters modes (empty parity, STATIC
  literal+NUL parity, zero-alloc bound, ns/op timing), and the committed
  ``PerfBytestringJsonOptCheck`` runs green in both modes (firing floors
  on all three real fixtures, verify + byte-identical round-trips,
  counted-loop residual pin, no-new-flags scan).
* negative (-): every refusal leg (past-end empties, PURE non-empty,
  STATIC overrun, frozen destination, closed source, wrong carriers,
  negative length) fails closed with identical exception types; the probe
  run asserts every ``neg-`` line passes.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
COMPILER_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfBytestringJsonOptCheck.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ByteArrayEmptyProbeCheck.java"
ADDR_COPY_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java"

BUILD_JARS = (
    ROOT / ".build/jvm/ghc-jvm-rts.jar",
    ROOT / ".build/jvm/ghc-jvm-compiler.jar",
    ROOT / ".build/jvm/ghc-jvm-compiler-test.jar",
)

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"))
JAVA = JAVA_HOME / "bin/java"
JAVAC = JAVA_HOME / "bin/javac"

# Files in the lane work order: only these may change vs HEAD.
SCOPE_FILES = (
    "CharBuilderSinkPass.java",
    "CountedArrayLoopPass.java",
    "ByteArray.java",
    "ByteArrayOps.java",
    "ByteArrayAddrCopyOps.java",
    "ByteArrayPointerOps.java",
    "ListOps.java",
    "ByteArrayEmptyProbeCheck.java",
    "PerfBytestringJsonOptCheck.java",
    "test_perf_bytestring_json_opt_triad.py",
)

# Sibling-owned / harness-owned files this lane must never touch.
FORBIDDEN_TOUCHED = (
    "JstgOpt.java",
    "PapForwardSplicePass.java",
    "Admission.java",
    "Codegen.java",
    "Main.java",
    "Weak.java",
    "ForeignPtrOps.java",
    "MVar.java",
    "CatchFrame.java",
    "Fiber.java",
    "BigNatOps.java",
    "AsyncReq.java",
    "Reexec.java",
)

MARKERS = (
    "Empty-copy probe segment",
    "ByteArrayEmptyProbeCheck",
    "PerfBytestringJsonOptCheck",
)

EXPECTED_NEG_LINES = (
    "ok neg-pure-empty-dst-past-end",
    "ok neg-pure-nonempty-refused",
    "ok neg-static-overrun",
    "ok neg-frozen-dst-empty",
    "ok neg-wrong-src",
    "ok neg-wrong-dst",
    "ok neg-closed-src-empty",
    "ok neg-len",
)

EXPECTED_POS_LINES = (
    "ok empty-pure-end-exact-noop",
    "ok empty-static-no-nul-write",
    "ok static-literal-plus-nul",
    "ok empty-probe-zero-alloc",
)

EXPECTED_COMPILER_LINES = (
    "p0.json-main-cbs-floor",
    "p0.json-lib-cbs-floor",
    "p0.bs-pack-counted-floor",
    "p0.counted-loop-zero-rewrite",
    "p0.no-new-flags-ByteArrayAddrCopyOps.java",
)


def _java_runs() -> bool:
    return JAVA.is_file() and JAVAC.is_file()


def _git_repo() -> bool:
    proc = subprocess.run(["git", "rev-parse", "--is-inside-work-tree"],
                          cwd=str(ROOT), capture_output=True, text=True,
                          timeout=60)
    return proc.returncode == 0


def _provider_jars() -> list[str]:
    deps = Path(os.environ.get("BUILD_ROOT", str(ROOT / ".build"))) / "deps"
    jars = sorted(str(p) for p in deps.glob("*.jar")) if deps.is_dir() else []
    return jars


def _build_rts_classes(tmpdir: Path) -> Path:
    classes = tmpdir / "classes"
    classes.mkdir(parents=True, exist_ok=True)
    sources = [str(p) for p in RTS_SRC.rglob("*.java")]
    assert sources, "no RTS sources found"
    cmd = [str(JAVAC), "--release", "25", "-Xlint:all", "-Werror",
           "-d", str(classes), *sources, str(RTS_CHECK)]
    jars = _provider_jars()
    assert jars, "pinned provider jars missing under <build-root>/deps"
    cmd[cmd.index("-d") + 2:cmd.index("-d") + 2] = ["-cp", ":".join(jars)]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=BUILD_TIMEOUT)
    if proc.returncode != 0:
        raise AssertionError("strict javac failed:\n" + (proc.stderr or "")[-4000:])
    return classes


def _run_java(cp: str, main: str, extra: list[str]) -> subprocess.CompletedProcess:
    cmd = [str(JAVA), "-Xmx384m", "-Xverify:all", *extra,
           "-cp", cp, main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


class RegressionTests(unittest.TestCase):
    """Regression: pins, scope freeze, and spec-hygiene scans."""

    def test_note_pins(self) -> None:
        src = ADDR_COPY_OPS.read_text()
        self.assertIn("Note [Empty-copy probe segment]", src)
        self.assertGreaterEqual(src.count("See Note [Empty-copy probe segment]"), 2,
                                msg="both probes must link the Note")
        self.assertIn("EMPTY_PROBE_SEGMENT", src)
        # Exactly one wrapping allocation may remain: the shared constant's
        # own definition. Both probe sites must use the constant.
        self.assertEqual(src.count("MemorySegment.ofArray(new byte[0])"), 1,
                         msg="only the shared constant may wrap byte[0]")
        self.assertGreaterEqual(src.count("EMPTY_PROBE_SEGMENT"), 3,
                                msg="definition plus both probe sites")

    def test_scope_frozen(self) -> None:
        if not _git_repo():
            self.skipTest("no git worktree (scope compare skipped)")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src",
             "jvm/rts/test", "jvm/compiler/src", "jvm/compiler/test",
             "tests/bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip()]
        for line in touched:
            for name in FORBIDDEN_TOUCHED:
                if line.strip().endswith(name):
                    self.fail(f"lane touched forbidden file: {line}")
            if "benchmarks/suite" in line:
                self.fail(f"lane touched benchmark corpus: {line}")
        for line in touched:
            if line.strip().endswith(".java") or line.strip().endswith(".py"):
                self.assertTrue(
                    any(line.strip().endswith(n) for n in SCOPE_FILES),
                    msg=f"unexpected lane edit: {line}")

    def test_no_benchmark_special_casing(self) -> None:
        for path in (ADDR_COPY_OPS, RTS_CHECK, COMPILER_CHECK):
            src = path.read_text()
            # Strip block comments, line comments, and string literals:
            # kebab-case benchmark names can only occur there (they are
            # not valid Java identifiers), and fixture paths are required
            # string literals in the compiler check.
            code = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
            code = "\n".join(
                line.split("//")[0] for line in code.splitlines())
            code = re.sub(r'"(?:[^"\\]|\\.)*"', '""', code).lower()
            for token in ("nofib", "criterion", "benchmark suite",
                          "microbenchmark", "benchmark-name", "hot-methods",
                          "perfname", "benchname", "bytestringbuilder",
                          "jsonparserender", "builderbinary",
                          "hotmethods", "perfname"):
                self.assertNotIn(token, code,
                                 msg=f"benchmark-specific token in "
                                     f"{path.name}: {token}")

    def test_no_new_flags(self) -> None:
        for path in (ADDR_COPY_OPS,):
            src = path.read_text()
            props = set(re.findall(r'getBoolean\("([^"]+)"\)', src))
            props |= set(re.findall(r'getProperty\("([^"]+)"\)', src))
            for prop in props:
                self.assertTrue(
                    prop in ("ghcjvm.checkPrimBounds", "ghcjvm.allowUserFfi")
                    or not prop.startswith("ghcjvm."),
                    msg=f"new flag read in {path.name}: {prop}")

    def test_strict_javac_release_25(self) -> None:
        if not _java_runs():
            self.skipTest("temurin 25 toolchain not available")
        tmpdir = tempfile.TemporaryDirectory(prefix="bytestring-json-opt-")
        self.addCleanup(tmpdir.cleanup)
        classes = _build_rts_classes(Path(tmpdir.name))
        self.assertTrue(
            (classes / "ghcjvm/rts/ByteArrayEmptyProbeCheck.class").is_file())
        print("strict javac --release 25 -Xlint:all -Werror ok")


class ProbeCache:
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    proc_default: subprocess.CompletedProcess | None = None
    proc_int: subprocess.CompletedProcess | None = None
    compiler_default: subprocess.CompletedProcess | None = None
    compiler_int: subprocess.CompletedProcess | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls._ready:
            return
        assert _java_runs(), "temurin 25 java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="bytestring-json-opt-run-")
        cls._tmpdirs.append(tmpdir)
        cls.classes = _build_rts_classes(Path(tmpdir.name))
        cp = str(cls.classes)
        cls.proc_default = _run_java(cp, "ghcjvm.rts.ByteArrayEmptyProbeCheck", [])
        cls.proc_int = _run_java(cp, "ghcjvm.rts.ByteArrayEmptyProbeCheck",
                                 ["-Xint", "-Dghcjvm.allowUserFfi=true",
                                  "-Dghcjvm.rts.counters=true"])
        for jar in BUILD_JARS:
            if not jar.is_file():
                raise AssertionError(f"missing build jar: {jar}")
        ccp = ":".join(str(j) for j in BUILD_JARS)
        cls.compiler_default = _run_java(
            ccp, "ghcjvm.compiler.PerfBytestringJsonOptCheck", [])
        cls.compiler_int = _run_java(
            ccp, "ghcjvm.compiler.PerfBytestringJsonOptCheck",
            ["-Xint", "-Dghcjvm.allowUserFfi=true",
             "-Dghcjvm.rts.counters=true"])
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): both live probes engage every repaired/covered lane."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure()

    def _assert_green(self, proc: subprocess.CompletedProcess, tag: str) -> str:
        assert proc is not None
        self.assertEqual(proc.returncode, 0,
                         msg=f"{tag} failed:\n" + (proc.stdout or "")[-3000:]
                         + "\n" + (proc.stderr or "")[-2000:])
        out = proc.stdout or ""
        self.assertNotIn("FAIL ", out, msg=f"{tag} reported failures")
        return out

    def test_rts_probe_green_both_modes(self) -> None:
        assert ProbeCache.proc_default is not None
        assert ProbeCache.proc_int is not None
        out_d = self._assert_green(ProbeCache.proc_default, "rts-default")
        out_i = self._assert_green(ProbeCache.proc_int, "rts-xint")
        for token in EXPECTED_POS_LINES:
            self.assertIn(token, out_d, msg=f"default probe missed {token}")
            self.assertIn(token, out_i, msg=f"xint probe missed {token}")
        m = re.search(r"ByteArrayEmptyProbeCheck: (\d+)/(\d+)", out_d)
        self.assertIsNotNone(m, msg="missing summary line")
        assert m is not None
        self.assertEqual(int(m.group(1)), int(m.group(2)))
        print(f"rts probe cases passed: {m.group(1)}")

    def test_rts_alloc_bound_and_timing(self) -> None:
        assert ProbeCache.proc_default is not None
        out = ProbeCache.proc_default.stdout or ""
        m = re.search(r"perf empty-probe-alloc-bytes-per-op ([0-9.eE+-]+)", out)
        self.assertIsNotNone(m, msg="missing alloc metric")
        assert m is not None
        self.assertLess(float(m.group(1)), 1.0)
        n = re.search(r"perf empty-probe-ns-per-op ([0-9.eE+-]+)", out)
        self.assertIsNotNone(n, msg="missing timing metric")
        assert n is not None
        print(f"empty-probe bytes/op={m.group(1)} ns/op={n.group(1)}")

    def test_compiler_probe_green_both_modes(self) -> None:
        assert ProbeCache.compiler_default is not None
        assert ProbeCache.compiler_int is not None
        out_d = self._assert_green(ProbeCache.compiler_default, "compiler-default")
        out_i = self._assert_green(ProbeCache.compiler_int, "compiler-xint")
        for token in EXPECTED_COMPILER_LINES:
            self.assertIn(token, out_d, msg=f"default probe missed {token}")
            self.assertIn(token, out_i, msg=f"xint probe missed {token}")
        m = re.search(r"PerfBytestringJsonOptCheck: (\d+)/(\d+)", out_d)
        self.assertIsNotNone(m, msg="missing summary line")
        assert m is not None
        self.assertEqual(int(m.group(1)), int(m.group(2)))
        print(f"compiler probe cases passed: {m.group(1)}")

    def test_alloc_bound_non_vacuous(self) -> None:
        """The pre-fix shape (fresh segment per probe) exceeds the bound."""
        assert ProbeCache.classes is not None
        probe = ProbeCache.classes.parent / "OldShape.java"
        probe.write_text(
            "import com.sun.management.ThreadMXBean;\n"
            "import java.lang.management.ManagementFactory;\n"
            "public final class OldShape {\n"
            "  public static void main(String[] a) {\n"
            "    ThreadMXBean tmx = (ThreadMXBean) ManagementFactory.getThreadMXBean();\n"
            "    long tid = Thread.currentThread().threadId();\n"
            "    for (int i = 0; i < 20000; i++) { blackhole(); }\n"
            "    int rounds = 100000;\n"
            "    long a0 = tmx.getThreadAllocatedBytes(tid);\n"
            "    for (int i = 0; i < rounds; i++) { blackhole(); }\n"
            "    long a1 = tmx.getThreadAllocatedBytes(tid);\n"
            "    System.out.println(\"oldshape-bytes-per-op \"\n"
            "        + ((double) (a1 - a0) / rounds));\n"
            "  }\n"
            "  static void blackhole() {\n"
            "    java.lang.ref.Reference.reachabilityFence(\n"
            "        java.lang.foreign.MemorySegment.ofArray(new byte[0]));\n"
            "  }\n"
            "}\n")
        build = subprocess.run(
            [str(JAVAC), "--release", "25", "-d", str(ProbeCache.classes),
             str(probe)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
        self.assertEqual(build.returncode, 0, msg=(build.stderr or "")[-2000:])
        run = _run_java(str(ProbeCache.classes), "OldShape", [])
        self.assertEqual(run.returncode, 0, msg=(run.stderr or "")[-2000:])
        m = re.search(r"oldshape-bytes-per-op ([0-9.eE+-]+)", run.stdout or "")
        self.assertIsNotNone(m, msg="missing old-shape metric")
        assert m is not None
        old = float(m.group(1))
        print(f"old-shape bytes/op={old} (must exceed the <1.0 bound)")
        self.assertGreater(old, 1.0)


class NegativeTests(unittest.TestCase):
    """Negative (-): refusal legs fail closed on both overloads."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure()

    def test_refusals_present_both_modes(self) -> None:
        assert ProbeCache.proc_default is not None
        assert ProbeCache.proc_int is not None
        for tag, proc in (("default", ProbeCache.proc_default),
                          ("xint", ProbeCache.proc_int)):
            assert proc is not None
            out = proc.stdout or ""
            for token in EXPECTED_NEG_LINES:
                self.assertIn(token, out,
                              msg=f"{tag} probe missed {token}")

    def test_exception_parity_tokens(self) -> None:
        ops = ADDR_COPY_OPS.read_text()
        for token in ("IndexOutOfBoundsException(", "IllegalStateException(",
                      "IllegalArgumentException("):
            self.assertIn(token, ops)


if __name__ == "__main__":
    unittest.main(verbosity=2)
