# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(counted-array-affine-opt) P0 (CountedArrayLoopPass affine-derived index / double-bound loops).

What changed (100% general AST/guard analysis, INV-QUAL-006):

* ``jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java`` only:
  (1) the loop-head parser now covers an offset-addition prelude
  (``case +#(base, raw) of d``) followed by two nested single-bound tests
  proving ``0 <= d < len`` in either nesting order (``Note [Affine counted
  index]``), with the reduce/fill builders dispatching on the head-bound
  derived index and threading the raw counter for the scalar epilogue;
  every non-affine shape (scaled/differenced preludes, non-literal lower
  bounds, ``<=#``/``>#``, double-upper layouts, negative steps,
  loop-carried buffers, raw-counter-valued fills) fails open;
  (2) the join-counted-unroll rule is repaired so its documented shape
  (bounds/load/touch prefix ending in a counter switch with a literal
  entry) actually fires: the callee gate allows substituted/freshened
  in-nest references, the copier freshens arm binders, and duplicate binder
  keys fail closed (``Note [Join unroll in-nest references]``).
  No benchmark-name/symbol special-casing, no new ``-Dghcjvm.*`` flags.
* New ``jvm/compiler/test/ghcjvm/compiler/PerfCountedArrayAffineOptCheck.java``
  plus this triad module; the only other touch is the mandated gate-2
  update in ``PerfBytestringJsonOptCheck.java`` (its own docstring requires
  the residual pin to become a firing floor once the affine gap closes:
  bytestring ``Main`` now fires >= 3, JSON docs stay zero).

INV-QUAL-007 triad mapping (all legs live in this module plus the check):

* regression: the two ``Note [...]`` pins plus their ``See Note`` links,
  the strict file-ownership freeze (only the pass, the new check, and this
  triad may change; sibling passes, ``Main``/``Codegen``, ``jvm/rts/**``,
  ``native-hs/**``, and ``benchmarks/suite`` are forbidden), the
  no-benchmark-literal scan, the no-new-flag scan, and the
  ``before`` evidence (the pre-fix probe recorded zero
  ``counted-array-loop`` matches on the hot bytestring document; the new
  gate 1 asserts strictly positive firing, so it fails on the old pass).
* positive (+): the committed ``PerfCountedArrayAffineOptCheck`` runs green
  under ``-Xverify:all`` in both default and ``-Xint`` + user-FFI/counters
  modes: real bytestring firing (3 join-unroll sites, verify, round-trip,
  Main-compile zero-refused, loader verify, JSON still zero), synthetic
  affine fill+reduce (verify, exact rule counts, round-trip, and executed
  none-vs-default-vs-Java parity across lengths and bases).
* negative (-): seven refusal shapes (scaled prelude, wrong-direction bound,
  negative step, double upper bound, loop-carried buffer, raw-counter-valued
  fill, formal tail-return exit) each fail closed with zero rewrites for the
  offending loop; the run asserts every ``neg-``/``refused`` line in both modes.
"""
from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfCountedArrayAffineOptCheck.java"

BUILD_ROOT = Path(os.environ.get("BUILD_ROOT", str(ROOT / ".build")))
CLASS_DIRS = (
    BUILD_ROOT / "jvm/rts",
    BUILD_ROOT / "jvm/compiler",
    BUILD_ROOT / "jvm/compiler-test",
)
# Fallback jars (used only when a class dir is missing).
BUILD_JARS = (
    BUILD_ROOT / "jvm/ghc-jvm-rts.jar",
    BUILD_ROOT / "jvm/ghc-jvm-compiler.jar",
    BUILD_ROOT / "jvm/ghc-jvm-compiler-test.jar",
)

RUN_TIMEOUT = 1500
# The -Xint leg interprets every pipeline and JIT-built Main.compile; under
# shared-host load it needs a multiple of the default budget.
RUN_TIMEOUT_XINT = 5400

JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"))
JAVA = JAVA_HOME / "bin/java"

# Files in the lane work order: only these may change vs HEAD.
SCOPE_FILES = (
    "CountedArrayLoopPass.java",
    "PerfCountedArrayAffineOptCheck.java",
    "PerfBytestringJsonOptCheck.java",
    "test_perf_counted_array_affine_opt_triad.py",
)

# Sibling-owned / harness-owned files this lane must never touch.
FORBIDDEN_TOUCHED = (
    "JstgOpt.java",
    "PapForwardSplicePass.java",
    "CharBuilderSinkPass.java",
    "SmallWrapperInlinePass.java",
    "ForwarderCallThroughPass.java",
    "IntWordConstFoldPass.java",
    "Main.java",
    "Codegen.java",
)

FORBIDDEN_DIRS = (
    "jvm/rts/",
    "native-hs/",
    "benchmarks/suite",
)

EXPECTED_POS_LINES = (
    "ok paao.bs-affine-fires",
    "ok paao.bs-affine-rewrites",
    "ok paao.bs-join-unroll-fires",
    "ok paao.bs-verify-post-opt",
    "ok paao.main-compile-bytestring-builder-binary",
    "ok paao.zero-refused-bytestring-builder-binary",
    "ok paao.loader-verify-bytestring-builder-binary",
    "ok paao.json-still-zero",
    "ok paao.affine-head-matches",
    "ok paao.affine-fill-reduce-unroll",
    "ok paao.parity-affCk-len1024-base0",
    "ok paao.parity-swCk-len44-seed7",
)

EXPECTED_NEG_LINES = (
    "neg-scaled-prelude-refused",
    "neg-le-bound-refused",
    "neg-neg-step-refused",
    "neg-double-upper-refused",
    "neg-threaded-buffer-refused",
    "neg-raw-value-refused",
    "neg-formal-exit-refused",
)


def _java_runs() -> bool:
    return JAVA.is_file()


def _git_repo() -> bool:
    proc = subprocess.run(["git", "rev-parse", "--is-inside-work-tree"],
                          cwd=str(ROOT), capture_output=True, text=True,
                          timeout=60)
    return proc.returncode == 0


def _cp() -> str:
    parts = []
    for d, j in zip(CLASS_DIRS, BUILD_JARS):
        if d.is_dir():
            parts.append(str(d))
        elif j.is_file():
            parts.append(str(j))
        else:
            raise AssertionError(f"missing build classes and jar: {d} / {j}")
    return ":".join(parts)


def _run_check(extra: list[str], timeout: int) -> subprocess.CompletedProcess:
    cmd = [str(JAVA), "-Xmx2g", "-Xverify:all", *extra,
           "-cp", _cp(), "ghcjvm.compiler.PerfCountedArrayAffineOptCheck"]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=timeout)
    if proc.returncode != 0 and "ClassNotFoundException" in (
            proc.stderr or ""):
        raise AssertionError(
            "stale build classes: re-run "
            "make rts-build-fast compiler-build-fast compiler-test-build-fast")
    return proc


class ProbeCache:
    _ready = False
    proc_default: subprocess.CompletedProcess | None = None
    proc_int: subprocess.CompletedProcess | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls._ready:
            return
        assert _java_runs(), "temurin 25 java is required"
        cls.proc_default = _run_check([], RUN_TIMEOUT)
        cls.proc_int = _run_check(
            ["-Xint", "-Dghcjvm.allowUserFfi=true",
             "-Dghcjvm.rts.counters=true"],
            RUN_TIMEOUT_XINT)
        cls._ready = True


class RegressionTests(unittest.TestCase):
    """Regression: pins, scope freeze, and spec-hygiene scans."""

    def test_note_pins(self) -> None:
        src = PASS.read_text()
        self.assertIn("Note [Affine counted index]", src)
        self.assertIn("Note [Join unroll in-nest references]", src)
        self.assertGreaterEqual(
            src.count("See Note [Affine counted index]"), 3,
            msg="affine Note must be linked from its use sites")
        self.assertGreaterEqual(
            src.count("See Note [Join unroll in-nest references]"), 1,
            msg="unroll Note must be linked from its use sites")
        self.assertIn("headSpine", src)
        self.assertIn("unrollBinderKeys", src)
        self.assertIn("hasDuplicateBinds", src)

    def test_scope_frozen(self) -> None:
        if not _git_repo():
            self.skipTest("no git worktree (scope compare skipped)")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/compiler/src",
             "jvm/compiler/test", "tests/bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip()]
        for line in touched:
            for name in FORBIDDEN_TOUCHED:
                if line.strip().endswith(name):
                    self.fail(f"lane touched forbidden file: {line}")
            for d in FORBIDDEN_DIRS:
                if d in line:
                    self.fail(f"lane touched forbidden dir: {line}")
        for line in touched:
            if line.strip().endswith(".java") or line.strip().endswith(".py"):
                self.assertTrue(
                    any(line.strip().endswith(n) for n in SCOPE_FILES),
                    msg=f"unexpected lane edit: {line}")

    def test_no_benchmark_special_casing(self) -> None:
        for path in (PASS, CHECK,
                     ROOT / "jvm/compiler/test/ghcjvm/compiler"
                     / "PerfBytestringJsonOptCheck.java"):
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
                          "hotmethods"):
                self.assertNotIn(token, code,
                                 msg=f"benchmark-specific token in "
                                     f"{path.name}: {token}")

    def test_no_new_flags(self) -> None:
        src = PASS.read_text()
        props = set(re.findall(r'getBoolean\("([^"]+)"\)', src))
        props |= set(re.findall(r'getProperty\("([^"]+)"\)', src))
        for prop in props:
            self.assertEqual(prop, "ghcjvm.w34q.disable",
                             msg=f"new flag read in pass: {prop}")
        csrc = CHECK.read_text()
        cprops = set(re.findall(r'getProperty\("([^"]+)"\)', csrc))
        for prop in cprops:
            self.assertEqual(prop, "ghcjvm.opt.jstg",
                             msg=f"new flag read in check: {prop}")

    def test_strict_javac_check(self) -> None:
        """The new check compiles under strict release-25 -Werror."""
        javac = JAVA_HOME / "bin/javac"
        if not javac.is_file():
            self.skipTest("temurin 25 toolchain not available")
        validator = BUILD_ROOT / "jvm/validator"
        rts = BUILD_ROOT / "jvm/rts"
        self.assertTrue(validator.is_dir() and rts.is_dir(),
                        msg="build classes missing: run the -fast targets")
        import tempfile
        tmpdir = tempfile.TemporaryDirectory(prefix="paao-strict-")
        self.addCleanup(tmpdir.cleanup)
        cmd = [str(javac), "--release", "25", "-Xlint:all", "-Werror",
               "-d", tmpdir.name,
               "-cp", f"{rts}{os.pathsep}{validator}",
               str(CHECK), "-sourcepath",
               f"{ROOT}/jvm/compiler/src{os.pathsep}{ROOT}/jvm/compiler/test"]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=600)
        self.assertEqual(proc.returncode, 0,
                         msg="strict javac failed:\n"
                         + (proc.stderr or "")[-2000:])


class PositiveTests(unittest.TestCase):
    """Positive (+): the committed check is green in both modes."""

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

    def test_check_green_both_modes(self) -> None:
        assert ProbeCache.proc_default is not None
        assert ProbeCache.proc_int is not None
        out_d = self._assert_green(ProbeCache.proc_default, "default")
        out_i = self._assert_green(ProbeCache.proc_int, "xint")
        for token in EXPECTED_POS_LINES:
            self.assertIn(token, out_d, msg=f"default probe missed {token}")
            self.assertIn(token, out_i, msg=f"xint probe missed {token}")
        for tag, out in (("default", out_d), ("xint", out_i)):
            m = re.search(
                r"PerfCountedArrayAffineOptCheck: (\d+)/(\d+)", out)
            self.assertIsNotNone(m, msg=f"missing summary line ({tag})")
            assert m is not None
            self.assertEqual(int(m.group(1)), int(m.group(2)))
            print(f"{tag} cases passed: {m.group(1)}")

    def test_firing_strictly_positive(self) -> None:
        assert ProbeCache.proc_default is not None
        out = ProbeCache.proc_default.stdout or ""
        m = re.search(r"matched=(\d+) rewritten=(\d+)", out)
        self.assertIsNotNone(m, msg="missing real-doc firing line")
        assert m is not None
        self.assertGreater(int(m.group(1)), 0)
        self.assertEqual(int(m.group(1)), int(m.group(2)))

    def test_parity_sweep_complete(self) -> None:
        assert ProbeCache.proc_default is not None
        out = ProbeCache.proc_default.stdout or ""
        parity = re.findall(r"ok paao\.parity-affCk-len\d+-base-?\d+", out)
        # 8 lengths x 3 bases, none and default agree with the Java reference.
        self.assertEqual(len(parity), 24,
                         msg=f"incomplete affCk parity sweep: {len(parity)}")
        swparity = re.findall(r"ok paao\.parity-swCk-len\d+-seed-?\d+", out)
        # 9 lengths x 3 seeds, none and default agree with the Java reference.
        self.assertEqual(len(swparity), 27,
                         msg=f"incomplete swCk parity sweep: {len(swparity)}")


class NegativeTests(unittest.TestCase):
    """Negative (-): refusal legs fail closed in both modes."""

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


if __name__ == "__main__":
    unittest.main(verbosity=2)
