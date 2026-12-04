"""Lane perf(int-word-counted-b3) triad: + / - / regression over the B3
optimizer extensions (IntWord conversions, enum-fold combining spine,
counted-array void-touch).

Scope (the only files this lane may touch vs HEAD)::

    jvm/compiler/src/ghcjvm/compiler/opt/IntWordConstFoldPass.java
    jvm/compiler/src/ghcjvm/compiler/opt/EnumFoldFusionPass.java
    jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java
    jvm/compiler/test/ghcjvm/compiler/PerfIntWordCountedB3Check.java
    tests/bench/test_perf_intword_counted_b3_triad.py  (this file)

Plus ``flag-sprawl-registry.json`` only if ``audit_flag_sprawl.py``
requires a count sync (no new flags are added, so no touch expected).

Gates (INV-QUAL-007):

* Positive (+): ``PerfIntWordCountedB3Check`` is green in default and
  ``-Xint`` modes (all three extensions firing, real-corpus cleanup,
  folded-literals admission + Codegen + Loader proof).
* Negative (-): the same check's refusal legs stay green (over-wide and
  non-literal conversions, pre-load/repeated/non-void/varying touches,
  bare combining lets, literal thread args).
* Regression: the new-behavior legs fail on the pre-fix passes
  (``const-op-fold`` conversions, seq-combining fusion, touch reduce)
  while the old-behavior legs keep passing; the lane-presence asserts
  pin the new code shapes in the committed passes.

Command (from the repo root, Temurin 25 on PATH or JAVA_HOME)::

    python3 -m unittest tests.bench.test_perf_intword_counted_b3_triad -v
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent.parent
TESTS_BENCH = ROOT / "tests/bench"

JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"))
JAVA = JAVA_HOME / "bin/java"
JAVAC = JAVA_HOME / "bin/javac"

# Files in the lane work order: only these may change vs HEAD.
SCOPE_FILES = (
    "IntWordConstFoldPass.java",
    "EnumFoldFusionPass.java",
    "CountedArrayLoopPass.java",
    "PerfIntWordCountedB3Check.java",
    "test_perf_intword_counted_b3_triad.py",
)

# Exact owned paths (edit allow-list for commit review).
OWNED_PATHS = (
    "jvm/compiler/src/ghcjvm/compiler/opt/IntWordConstFoldPass.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/EnumFoldFusionPass.java",
    "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfIntWordCountedB3Check.java",
    "tests/bench/test_perf_intword_counted_b3_triad.py",
)

# Commit messages and out-of-scope trees this lane must never touch.
COMMIT_MSG = "Goal-0005-Category: none"
FORBIDDEN_TOUCHED = (
    "Codegen.java",
    "JstgOpt.java",
)
FORBIDDEN_DIRS = (
    "benchmarks/suite",
)

# The new-behavior assertion lines the committed check must print green.
EXPECTED_POS_LINES = (
    "ok b3.conv-folds-fire",
    "ok b3.conv-value-int2Word#",
    "ok b3.conv-value-word2Int#",
    "ok b3.conv-value-intToInt64#",
    "ok b3.conv-value-int64ToWord64#",
    "ok b3.conv-value-word32ToWord#",
    "ok b3.conv-value-wordToWord32#",
    "ok b3.conv-value-word8ToWord#",
    "ok b3.conv-value-wordToWord8#",
    "ok b3.bytearray-conv-clean",
    "ok b3.bytearray-conv-fires",
    "ok b3.bytestring-conv-clean",
    "ok b3.folded-literals-clean",
    "ok b3.folded-literals-codegen",
    "ok b3.folded-literals-loader",
    "ok b3.enum-seq-fuse-fires",
    "ok b3.enum-head-still-fuses",
    "ok b3.touch-reduce-fires",
    "ok b3.touch-reduce-rule",
)

# New-behavior legs that must FAIL on the pre-fix passes.
EXPECTED_REGRESSION_FAILS = (
    "b3.conv-folds-fire",
    "b3.enum-seq-fuse-fires",
    "b3.touch-reduce-fires",
)

# Old-behavior neighbor checks, run in both modes under -Xverify:all.
# PerfCountedArrayAffineOptCheck is deliberately NOT listed: its
# bytestring legs are refused by the V6.5 single-bind-let rule with and
# without this lane (loop-body-normalize output; reproduced with HEAD
# passes), so it is red at base and out of lane scope.
NEIGHBORS = (
    "ghcjvm.compiler.IntWordConstFoldCheck",
    "ghcjvm.compiler.EnumFoldFusionCheck",
    "ghcjvm.compiler.Wave34AVCountedArithDirectCheck",
)

RUN_TIMEOUT = 1500
RUN_TIMEOUT_AFFINE = 2400
RUN_TIMEOUT_XINT = 5400

BUILD_ROOT = ROOT / ".build"


def _git_repo() -> bool:
    proc = subprocess.run(
        ["git", "rev-parse", "--is-inside-work-tree"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    return proc.returncode == 0


def _java_cmd(extra_args=(), main="ghcjvm.compiler.PerfIntWordCountedB3Check"):
    cp = os.pathsep.join((
        str(BUILD_ROOT / "jvm/rts"),
        str(BUILD_ROOT / "jvm/compiler"),
        str(BUILD_ROOT / "jvm/compiler-test"),
    ))
    return ([str(JAVA), "-Xmx2g", "-Xverify:all", *extra_args,
             "-cp", cp, main])


def _run_check(extra_args=(), main="ghcjvm.compiler.PerfIntWordCountedB3Check",
               timeout=RUN_TIMEOUT):
    return subprocess.run(
        _java_cmd(extra_args, main), cwd=str(ROOT), capture_output=True,
        text=True, timeout=timeout)


def _head_has_fix() -> bool:
    """True when HEAD already contains the B3 lane extensions."""
    proc = subprocess.run(
        ["git", "show",
         "HEAD:jvm/compiler/src/ghcjvm/compiler/opt/EnumFoldFusionPass.java"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    return proc.returncode == 0 and "spliceSpine" in (proc.stdout or "")


def _build_prefix_classes(dest: Path) -> None:
    """Compile the HEAD (pre-fix) pass trio into dest (before/after proof)."""
    srcdir = dest / "src"
    for name in ("IntWordConstFoldPass.java", "EnumFoldFusionPass.java",
                 "CountedArrayLoopPass.java"):
        proc = subprocess.run(
            ["git", "show",
             f"HEAD:jvm/compiler/src/ghcjvm/compiler/opt/{name}"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if proc.returncode != 0:
            raise RuntimeError(f"git show HEAD:{name} failed")
        target = srcdir / "ghcjvm/compiler/opt" / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(proc.stdout)
    cp = os.pathsep.join((
        str(BUILD_ROOT / "jvm/rts"),
        str(BUILD_ROOT / "jvm/compiler"),
        str(BUILD_ROOT / "jvm/compiler-test"),
    ))
    outdir = dest / "classes"
    outdir.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [str(JAVAC), "--release", "25", "-cp", cp, "-d", str(outdir),
         str(srcdir / "ghcjvm/compiler/opt/IntWordConstFoldPass.java"),
         str(srcdir / "ghcjvm/compiler/opt/EnumFoldFusionPass.java"),
         str(srcdir / "ghcjvm/compiler/opt/CountedArrayLoopPass.java")],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)
    if proc.returncode != 0:
        raise RuntimeError("pre-fix compile failed:\n" + (proc.stderr or ""))


class ProbeCache:
    """Run the committed check (both modes) once; reuse across test legs."""

    proc_default = None
    proc_xint = None
    neigh_default = None
    neigh_xint = None

    @classmethod
    def ensure(cls) -> None:
        if cls.proc_default is None:
            cls.proc_default = _run_check()
        if cls.proc_xint is None:
            cls.proc_xint = _run_check(
                extra_args=("-Xint", "-Dghcjvm.allowUserFfi=true"),
                timeout=RUN_TIMEOUT_XINT)
        if cls.neigh_default is None:
            cls.neigh_default = {}
            for main in NEIGHBORS:
                timeout = (RUN_TIMEOUT_AFFINE if "Affine" in main
                           else RUN_TIMEOUT)
                cls.neigh_default[main] = _run_check(
                    main=main, timeout=timeout)
        if cls.neigh_xint is None:
            cls.neigh_xint = {}
            for main in NEIGHBORS:
                cls.neigh_xint[main] = _run_check(
                    extra_args=("-Xint", "-Dghcjvm.allowUserFfi=true"),
                    main=main, timeout=RUN_TIMEOUT_XINT)


class LaneScopeTests(unittest.TestCase):
    """Scope freeze, benchmark hygiene, flag hygiene, strict compile."""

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
        paths = [
            ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/IntWordConstFoldPass.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/EnumFoldFusionPass.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java",
            ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfIntWordCountedB3Check.java",
            TESTS_BENCH / "test_perf_intword_counted_b3_triad.py",
        ]
        for path in paths:
            src = path.read_text()
            code = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
            code = "\n".join(
                line.split("//")[0] for line in code.splitlines())
            code = re.sub(r'"(?:[^"\\]|\\.)*"', '""', code).lower()
            for token in ("nofib", "criterion", "benchmark suite",
                          "microbenchmark", "benchmark-name", "hot-methods",
                          "perfname", "benchname", "bytestringbuilder",
                          "jsonparserender", "builderbinary", "hotmethods",
                          "tail-sum", "thunksieve", "wordbitops"):
                self.assertNotIn(token, code,
                                 msg=f"benchmark-specific token in "
                                     f"{path.name}: {token}")

    def test_no_new_flags(self) -> None:
        for rel in ("jvm/compiler/src/ghcjvm/compiler/opt/IntWordConstFoldPass.java",
                    "jvm/compiler/src/ghcjvm/compiler/opt/EnumFoldFusionPass.java",
                    "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java"):
            src = (ROOT / rel).read_text()
            props = set(re.findall(r'getBoolean\("([^"]+)"\)', src))
            props |= set(re.findall(r'getProperty\("([^"]+)"\)', src))
            self.assertEqual(props, set(),
                             msg=f"new flag read in {rel}: {props}")
        csrc = (ROOT / "jvm/compiler/test/ghcjvm/compiler"
                / "PerfIntWordCountedB3Check.java").read_text()
        cprops = set(re.findall(r'getProperty\("([^"]+)"\)', csrc))
        self.assertEqual(cprops, set(),
                         msg=f"new flag read in check: {cprops}")

    def test_lane_code_present(self) -> None:
        """Timeless guard: the new lanes exist in the committed passes."""
        self.assertIn("int2Word#", (ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
                                    / "IntWordConstFoldPass.java").read_text())
        enum_src = (ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
                    / "EnumFoldFusionPass.java").read_text()
        self.assertIn("spliceSpine", enum_src)
        self.assertIn("peelSpine", enum_src)
        self.assertIn("Note [Enum-fold fusion]", enum_src)
        cal_src = (ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
                   / "CountedArrayLoopPass.java").read_text()
        self.assertIn("touchBufKey", cal_src)
        self.assertIn("Note [Touch keep-alive in counted loops]", cal_src)

    def test_strict_javac_check(self) -> None:
        """The new check compiles under strict release-25 -Werror."""
        if not JAVAC.is_file():
            self.skipTest("temurin 25 toolchain not available")
        check = (ROOT / "jvm/compiler/test/ghcjvm/compiler"
                 / "PerfIntWordCountedB3Check.java")
        rts = BUILD_ROOT / "jvm/rts"
        validator = BUILD_ROOT / "jvm/validator"
        self.assertTrue(rts.is_dir() and validator.is_dir(),
                        msg="build classes missing: run the -fast targets")
        tmpdir = tempfile.TemporaryDirectory(prefix="picb3-strict-")
        self.addCleanup(tmpdir.cleanup)
        cmd = [str(JAVAC), "--release", "25", "-Xlint:all", "-Werror",
               "-d", tmpdir.name,
               "-cp", f"{rts}{os.pathsep}{validator}",
               str(check), "-sourcepath",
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

    def _assert_green(self, proc, tag: str) -> str:
        assert proc is not None
        self.assertEqual(proc.returncode, 0,
                         msg=f"{tag} failed:\n" + (proc.stdout or "")[-3000:]
                         + "\n" + (proc.stderr or "")[-2000:])
        out = proc.stdout or ""
        self.assertNotIn("FAIL ", out, msg=f"{tag} reported failures")
        return out

    def test_check_green_both_modes(self) -> None:
        assert ProbeCache.proc_default is not None
        assert ProbeCache.proc_xint is not None
        out_d = self._assert_green(ProbeCache.proc_default, "default")
        out_i = self._assert_green(ProbeCache.proc_xint, "xint")
        for token in EXPECTED_POS_LINES:
            self.assertIn(token, out_d, msg=f"default probe missed {token}")
            self.assertIn(token, out_i, msg=f"xint probe missed {token}")
        for tag, out in (("default", out_d), ("xint", out_i)):
            m = re.search(
                r"PerfIntWordCountedB3Check: (\d+)/(\d+)", out)
            self.assertIsNotNone(m, msg=f"missing summary line ({tag})")
            assert m is not None
            self.assertEqual(int(m.group(1)), int(m.group(2)))
            print(f"{tag} cases passed: {m.group(1)}")

    def test_neighbors_green_both_modes(self) -> None:
        assert ProbeCache.neigh_default is not None
        assert ProbeCache.neigh_xint is not None
        for main in NEIGHBORS:
            out_d = self._assert_green(
                ProbeCache.neigh_default[main], f"neighbor default {main}")
            out_i = self._assert_green(
                ProbeCache.neigh_xint[main], f"neighbor xint {main}")
            self.assertNotIn("FAILURES", out_d)
            self.assertNotIn("FAILURES", out_i)

    def test_flag_sprawl_audit(self) -> None:
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        if proc.returncode == 0:
            return
        # Sparse worktrees distort absence-driven counts (files the audit
        # scans are simply not checked out), so a worktree --check failure
        # alone is not a slice verdict. The true gate is the same --check
        # over a pristine full-tree export of the committed HEAD overlaid
        # with this lane's owned files, using the worktree registry: it
        # must be fully clean, which pins that the slice's own count sync
        # (allowUserFfi test/override refs for this triad's -D strings,
        # plus ref line moves inside the owned passes) is exact and
        # nothing else drifted.
        print("worktree audit rc=%s; verifying full-export gate"
              % proc.returncode)
        rev_proc = subprocess.run(
            ["git", "rev-parse", "HEAD"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(rev_proc.returncode, 0, msg="git rev-parse failed")
        rev = (rev_proc.stdout or "").strip()
        self.assertRegex(rev, r"^[0-9a-f]{40}$")
        export = os.path.join(tempfile.gettempdir(),
                              "picb3-flagsprawl-" + rev)
        marker = os.path.join(export, "scripts", "audit_flag_sprawl.py")
        if not os.path.isfile(marker):
            shutil.rmtree(export, ignore_errors=True)
            os.makedirs(export, exist_ok=True)
            arch = subprocess.run(
                "git archive HEAD | tar -x -C '%s'" % export,
                shell=True, cwd=str(ROOT), capture_output=True,
                text=True, timeout=600)
            self.assertEqual(arch.returncode, 0,
                             msg="git archive HEAD export failed\n"
                             + (arch.stdout or "")[-2000:])
        for rel in OWNED_PATHS:
            src = ROOT / rel
            if src.is_file():
                dest = Path(export) / rel
                dest.parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(src, dest)
        registry = str(ROOT / "docs/reports/flag-sprawl-registry.json")
        self.assertTrue(os.path.isfile(registry),
                        msg="worktree flag-sprawl registry absent")
        full = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check",
             "--root", export, "--registry", registry],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(full.returncode, 0,
                         msg="full-export flag-sprawl audit must be clean\n"
                         + (full.stdout or "")[-4000:])
        self.assertNotIn("allowUserFfi", full.stdout)


class RegressionTests(unittest.TestCase):
    """Regression: new behavior fails on pre-fix passes (before/after)."""

    def test_prefix_fails_new_legs(self) -> None:
        if not _git_repo():
            self.skipTest("no git worktree (before/after skipped)")
        if _head_has_fix():
            self.skipTest("HEAD already contains the B3 lanes: the standing "
                          "new-behavior asserts above guard the behavior")
        tmpdir = tempfile.TemporaryDirectory(prefix="picb3-prefix-")
        self.addCleanup(tmpdir.cleanup)
        _build_prefix_classes(Path(tmpdir.name))
        cp = os.pathsep.join((
            str(Path(tmpdir.name) / "classes"),
            str(BUILD_ROOT / "jvm/rts"),
            str(BUILD_ROOT / "jvm/compiler"),
            str(BUILD_ROOT / "jvm/compiler-test"),
        ))
        proc = subprocess.run(
            [str(JAVA), "-Xmx2g", "-Xverify:all", "-cp", cp,
             "ghcjvm.compiler.PerfIntWordCountedB3Check"],
            cwd=str(ROOT), capture_output=True, text=True,
            timeout=RUN_TIMEOUT)
        out = (proc.stdout or "") + (proc.stderr or "")
        self.assertNotEqual(proc.returncode, 0,
                            msg="pre-fix run unexpectedly passed")
        for token in EXPECTED_REGRESSION_FAILS:
            self.assertIn("FAIL " + token, out,
                          msg=f"pre-fix run missed {token} failure:\n"
                          + out[-3000:])


if __name__ == "__main__":
    unittest.main()
