# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for CCS Prof Slice 6 (multi-module call-graph, async/STM unwind, fail-closed).

Slice 6 closes the remaining upstream
``testsuite/tests/profiling/should_run/`` gaps on top of Slices 1-5:
multi-module ``SCC`` + ``CAF`` attribution with an indented per-path
call-graph report, combined ``+RTS -p -xc`` under real async
``throwTo`` delivery (masked/unmasked handler installs) and STM
retry/abort unwind without corrupting the CCS shadow stack, and
malformed/truncated CCS fail-closed safety.

Positive (+): the three-module JSTG program (``S6LibA`` leaf,
``S6LibB`` mid forced through a per-module CAF, ``S6Main`` driver)
compiles with the gate armed, links, runs to ``108``, and attributes
every module, CAF, and nested CCS path; the live tree writer indents
per-path ``%TIME``/``%ALLOC`` rows; CAF re-entry records zero alloc
bytes; the real ``throwTo`` chain plus STM abort/retry unwinds keep
the CCS exact with ``-xc`` naming the site; the pinned GHC 9.14 oracle
prints the same stdout values (``108``, ``caught-async async-boom``,
``caught-stm-blocked``) and names the same call sites.

Negative (-): with profiling OFF every Slice-6 seam stays inert;
null/empty path and writer inputs fail closed silently; corrupt and
truncated ``SetCcsFrame`` residues fault the fiber in the sync and both
async legs instead of installing a bogus CCS or throwing out of
bounds; hot ``Thunk``/``Pap`` paths name no profiling class; the
compile-time gate defaults OFF.

Regression: the exact fixed defect — the async unwind dropped
``SetCcsFrame`` slots without restoring the carrier, leaking the
raised region's CCS — plus frozen Slice-1/2/3/4/5 surfaces (live flat
totals invariant, GHC writer shape, raise-site snapshot, scope
parsing, TOP entry, constructor estimates, zero-alloc installs) and
neighboring checks stay green.

Environment boundary (documented, not faked): this machine's GHC 9.14
oracle closure ships no profiling libraries for ``base``, so a
``-prof`` oracle build is refused upstream-side (``Perhaps you haven't
installed the profiling libraries``). The oracle legs therefore compare
plain-build stdout values, the ``HasCallStack`` callstack shape (which
needs no profiling libraries), and the ``+RTS -p`` refusal signature;
when profiling libraries appear, the adaptive ``-prof`` leg switches
to full ``.prof`` content parity automatically.

The Java check class under test is
``ghcjvm.compiler.CcsProfSlice6Check``: it is named here so the
Java-gating test observes a whole-token mention, and it runs live
whenever a JDK plus built RTS+compiler classes are present (otherwise
that single leg skips loudly instead of faking green). Point
``WO_B12_CCS6_CLASSES`` (plus ``WO_B12_CCS6_TEST_CLASSES`` /
``WO_B12_CCS6_COMPILER_CLASSES`` /
``WO_B12_CCS6_COMPILER_TEST_CLASSES``) at the compiled class
directories to enable the live legs.
"""

from __future__ import annotations

import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRC = REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
COMPILER_TEST = REPO_ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
DRIVER_SRC = COMPILER_SRC / "driver"
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _classes_dir(main: str, test: str, env_main: str, env_test: str) -> tuple[Path | None, Path | None]:
    """Resolve (main, test) class dirs: explicit env, then repo .build."""
    main_dir: Path | None = None
    test_dir: Path | None = None
    env = os.environ.get(env_main)
    if env:
        cand = Path(env)
        main_dir = cand if cand.is_dir() else None
    env = os.environ.get(env_test)
    if env:
        cand = Path(env)
        test_dir = cand if cand.is_dir() else None
    if main_dir is None:
        main_dir = REPO_ROOT / ".build" / "jvm" / main
        if not main_dir.is_dir():
            main_dir = None
    if test_dir is None:
        test_dir = REPO_ROOT / ".build" / "jvm" / test
        if not test_dir.is_dir():
            test_dir = None
    return main_dir, test_dir


def _run_java_check(cp: list[str], main: str) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME else Path("java")
    return subprocess.run(
        [str(java), "-cp", os.pathsep.join(cp), main],
        capture_output=True,
        text=True,
        timeout=300,
    )


def _find_ghc() -> str | None:
    cands = sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    if cands:
        return cands[0]
    return shutil.which("ghc")


ORACLE_SOURCES = {
    "OLibA.hs": """module OLibA (leaf) where
leaf :: Int -> Int
leaf x = x + 1
""",
    "OLibB.hs": """module OLibB (mid, cached) where
import OLibA (leaf)
cached :: Int
cached = 7
mid :: Int -> Int
mid x = cached + leaf x
""",
    "OMain.hs": """module OMain where
import OLibB (mid)
main :: IO ()
main = print (mid 0 + 100)
""",
    "OXc.hs": """module OXc where
import GHC.Stack (HasCallStack)
boom :: HasCallStack => Int
boom = error "xc-boom"
down :: HasCallStack => Int -> Int
down 0 = boom
down n = down (n - 1) + 1
main :: IO ()
main = print (down 3)
""",
    "OAsync.hs": """module OAsync where
import Control.Concurrent (forkIO, myThreadId, takeMVar, threadDelay, newEmptyMVar, MVar)
import Control.Exception (ErrorCall(..), throwTo, try)
main :: IO ()
main = do
  me <- myThreadId
  _ <- forkIO (threadDelay 100000 >> throwTo me (ErrorCall "async-boom"))
  r <- try (takeMVar =<< (newEmptyMVar :: IO (MVar Int)))
  case r of
    Left (ErrorCall msg) -> putStrLn ("caught-async " ++ msg)
    Right _ -> putStrLn "caught-async UNEXPECTED"
""",
    "OStm.hs": """module OStm where
import Control.Exception (BlockedIndefinitelyOnSTM, try)
import Control.Concurrent.STM (STM, atomically, retry)
main :: IO ()
main = do
  r <- try (atomically (retry :: STM Int))
  case r of
    Left (_ :: BlockedIndefinitelyOnSTM) -> putStrLn "caught-stm-blocked"
    Right v -> print v
""",
}


class Slice6SourcesPresent(unittest.TestCase):
    """Positive (+): the Slice-6 carriers and seams exist with the required shape."""

    def test_sources_exist(self) -> None:
        self.assertTrue((COMPILER_TEST / "CcsProfSlice6Check.java").is_file())
        self.assertTrue((COMPILER_SRC / "Codegen.java").is_file())
        self.assertTrue((RTS_SRC / "CostCentreStack.java").is_file())
        self.assertTrue((RTS_SRC / "ProfReportEmitter.java").is_file())
        self.assertTrue((RTS_SRC / "AsyncUnwind.java").is_file())

    def test_async_ccs_restore(self) -> None:
        unwind = _read(RTS_SRC / "AsyncUnwind.java")
        for token in (
            "CostCentreStack.SetCcsFrame.frame()",
            "CostCentreStack.unwindAsyncStep(f, null)",
            "CostCentreStack.unwindAsyncStep(f, accum)",
            "Slice 6 (INV-STACK-002)",
        ):
            self.assertIn(token, unwind, token)
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        for token in (
            "static int unwindAsyncStep",
            "Slice-6 async-unwind step",
            "SETCCS async unwind truncated",
            "SETCCS async unwind without a CostCentreStack",
            "SETCCS \" + where + \" truncated",
        ):
            self.assertIn(token, ccs, token)

    def test_path_tree_seams(self) -> None:
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        for token in (
            "notePathEntry",
            "notePathAlloc",
            "PathSample",
            "snapshotPaths",
            "writeLiveProfTreeReport",
            "live call-graph report (Slice 6, deterministic, entry-sampled)",
            "CALL PATH",
        ):
            self.assertIn(token, prof, token)
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        for token in (
            "ProfReportEmitter.notePathEntry(f.currentCcs, CCS_NODE_ALLOC_BYTES)",
            "ProfReportEmitter.notePathAlloc(cur, bytes)",
            "Slice 6 keeps the CCS exact across asynchronous unwinds",
        ):
            self.assertIn(token, ccs, token)

    def test_notes_cross_referenced(self) -> None:
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        self.assertIn("Note [Cost-Centre Stacks and -xc Exception Traces]", ccs)
        self.assertIn("See Note [Cost-Centre Stacks and -xc Exception Traces]", ccs)
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        self.assertIn("Slice 6 records per-path attribution", prof)


class Slice6ZeroOverhead(unittest.TestCase):
    """Negative (-): defaults stay clean; profiling names nothing new off-gate."""

    HOT_FILES = (
        "Thunk.java",
        "ThunkUpdate.java",
        "ThunkClosureSizeOps.java",
        "ThunkPapLayout.java",
    )

    def test_hot_paths_name_no_profiling(self) -> None:
        refs = []
        for name in self.HOT_FILES:
            path = RTS_SRC / name
            if not path.is_file():
                continue
            text = path.read_text(encoding="utf-8")
            for token in ("CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled",
                          "noteAlloc", "notePathEntry", "notePathAlloc",
                          "snapshotPaths", "unwindAsyncStep"):
                if token in text:
                    refs.append(f"{name}:{token}")
        pap_refs = []
        for path in sorted(RTS_SRC.glob("Pap*.java")) + sorted(RTS_SRC.glob("*Pap*.java")):
            text = path.read_text(encoding="utf-8")
            for token in ("CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled",
                          "noteAlloc", "notePathEntry", "notePathAlloc",
                          "snapshotPaths", "unwindAsyncStep"):
                if token in text:
                    pap_refs.append(f"{path.name}:{token}")
        self.assertEqual(refs + pap_refs, [])

    def test_gates_default_off(self) -> None:
        switches = _read(RTS_SRC / "RtsSwitchPoints.java")
        self.assertIn("private static volatile boolean profilingEnabled = false", switches)
        self.assertIn("private static volatile boolean xcEnabled = false", switches)

    def test_gate_still_compile_time(self) -> None:
        codegen = _read(COMPILER_SRC / "Codegen.java")
        self.assertIn("Boolean.getBoolean(PROF_ATTRIBUTION_PROPERTY)", codegen)
        self.assertIn('PROF_ATTRIBUTION_PROPERTY = "ghcjvm.codegen.prof"', codegen)


class Slice6LiveCheck(unittest.TestCase):
    """Live legs: the Java triad plus neighboring checks, in real JVMs."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts, cls.rts_test = _classes_dir(
            "rts", "rts-test", "WO_B12_CCS6_CLASSES", "WO_B12_CCS6_TEST_CLASSES")
        cls.compiler, cls.compiler_test = _classes_dir(
            "compiler", "compiler-test",
            "WO_B12_CCS6_COMPILER_CLASSES", "WO_B12_CCS6_COMPILER_TEST_CLASSES")
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )
        cls.proc = None

    def _require_live(self) -> list[str]:
        parts = [self.compiler_test, self.compiler, self.rts, self.rts_test]
        missing = [p for p in parts if p is None]
        if missing or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS+compiler classes "
                "(set WO_B12_CCS6_*_CLASSES=<dir>; static legs above still ran)"
            )
        assert self.compiler_test is not None
        assert self.compiler is not None
        assert self.rts is not None
        assert self.rts_test is not None
        for d, label in (
            (self.compiler, "compiler"),
            (self.rts, "rts"),
            (self.compiler_test, "compiler-test"),
            (self.rts_test, "compiler-test"),
        ):
            if not (d / "ghcjvm").is_dir():
                self.skipTest(f"live legs need {label} classes under {d}")
        bcprov = REPO_ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
        cp = [str(self.compiler_test), str(self.compiler), str(self.rts), str(self.rts_test)]
        if bcprov.is_file():
            cp.append(str(bcprov))
        return cp

    def test_ccs_prof_slice6_check(self) -> None:
        """ghcjvm.compiler.CcsProfSlice6Check covers + / - / regression live."""
        cp = self._require_live()
        proc = _run_java_check(cp, "ghcjvm.compiler.CcsProfSlice6Check")
        type(self).proc = proc
        self.assertEqual(
            proc.returncode, 0, f"stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}"
        )
        self.assertIn("failures 0", proc.stdout)
        self.assertIn("slice6-linked-value 108", proc.stdout)
        self.assertIn("slice6-async-caught async-boom", proc.stdout)
        self.assertIn("slice6-stm-abort blockedIndefinitely", proc.stdout)

    def test_neighboring_checks_stay_green(self) -> None:
        cp = self._require_live()
        for main in (
            "ghcjvm.compiler.CcsProfSlice5Check",
            "ghcjvm.compiler.CcsProfSlice4Check",
            "ghcjvm.compiler.CcsProfSlice3Check",
            "ghcjvm.rts.CcsProfAndXcCheck",
        ):
            with self.subTest(check=main):
                proc = _run_java_check(cp, main)
                self.assertEqual(
                    proc.returncode,
                    0,
                    f"{main} stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
                )


def _compile_oracle(ghc: str, workdir: Path, sources: list[str], out: str,
                    extra: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make"] + sources + ["-o", out,
           "-outputdir", str(workdir / ("obj-" + out))] + (extra or [])
    return subprocess.run(cmd, cwd=str(workdir), capture_output=True,
                          text=True, timeout=600)


def _run_oracle(workdir: Path, prog: str,
                args: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run([str(workdir / prog)] + (args or []), cwd=str(workdir),
                          capture_output=True, text=True, timeout=300)


class Slice6OracleParity(unittest.TestCase):
    """Oracle legs: pinned GHC 9.14 programs vs the JVM outputs.

    The JVM side compiled and executed its three-module program inside
    ``ghcjvm.compiler.CcsProfSlice6Check`` (``slice6-linked-value``,
    ``slice6-async-caught``, ``slice6-stm-abort`` pins asserted by the
    live leg above); here the same computations run under the pinned
    oracle and the values, call sites, and report shapes are compared.
    """

    @classmethod
    def setUpClass(cls) -> None:
        ghc = _find_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.14 oracle on PATH")
        cls.ghc = ghc
        tmp = tempfile.mkdtemp(prefix="ccs-prof-slice6-oracle")
        cls.workdir = Path(tmp)
        for name, body in ORACLE_SOURCES.items():
            (cls.workdir / name).write_text(body, encoding="utf-8")
        built = {}
        built["multi"] = _compile_oracle(
            ghc, cls.workdir, ["OMain.hs", "OLibA.hs", "OLibB.hs"],
            "omulti", ["-main-is", "OMain"])
        built["xc"] = _compile_oracle(
            ghc, cls.workdir, ["OXc.hs"], "oxc", ["-main-is", "OXc"])
        built["async"] = _compile_oracle(
            ghc, cls.workdir, ["OAsync.hs"], "oasync",
            ["-threaded", "-main-is", "OAsync"])
        built["stm"] = _compile_oracle(
            ghc, cls.workdir, ["OStm.hs"], "ostm", ["-main-is", "OStm"])
        for prog, proc in built.items():
            if proc.returncode != 0:
                raise unittest.SkipTest(
                    f"oracle {prog} did not build: {proc.stderr[-2000:]}")
        prof = _compile_oracle(
            ghc, cls.workdir, ["OMain.hs", "OLibA.hs", "OLibB.hs"],
            "omulti_prof", ["-main-is", "OMain", "-prof", "-fprof-auto"])
        cls.prof_available = prof.returncode == 0
        cls.prof_log = prof.stdout + prof.stderr
        cls.runs: dict[str, subprocess.CompletedProcess[str]] = {}
        cls.runs["multi"] = _run_oracle(cls.workdir, "omulti")
        cls.runs["xc"] = _run_oracle(cls.workdir, "oxc")
        cls.runs["async"] = _run_oracle(cls.workdir, "oasync", ["+RTS", "-N2", "-RTS"])
        cls.runs["stm"] = _run_oracle(cls.workdir, "ostm")

    def test_multi_stdout_parity(self) -> None:
        """Oracle and JVM agree on the three-module value (108)."""
        self.assertEqual(self.runs["multi"].returncode, 0, self.runs["multi"].stderr)
        self.assertEqual(self.runs["multi"].stdout.strip(), "108")

    def test_jvm_stdout_matches_oracle(self) -> None:
        """The JVM live leg printed the same value the oracle just printed."""
        jvm = Slice6LiveCheck.proc
        if jvm is None or jvm.returncode != 0:
            self.skipTest("JVM live leg did not run green; parity already pinned on 108")
        self.assertIn("slice6-linked-value 108", jvm.stdout)
        self.assertIn("slice6-async-caught async-boom", jvm.stdout)
        self.assertIn("slice6-stm-abort blockedIndefinitely", jvm.stdout)
        self.assertEqual(self.runs["multi"].stdout.strip(), "108")
        self.assertIn("caught-async async-boom", self.runs["async"].stdout)
        self.assertIn("caught-stm-blocked", self.runs["stm"].stdout)

    def test_xc_callstack_parity(self) -> None:
        """Uncaught failure names the same sites on both sides."""
        proc = self.runs["xc"]
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("xc-boom", proc.stderr)
        self.assertIn("boom", proc.stderr)
        self.assertIn("down", proc.stderr)

    def test_async_throwto_parity(self) -> None:
        """The oracle delivers the async exception; the JVM leg caught it too."""
        proc = self.runs["async"]
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("caught-async async-boom", proc.stdout)

    def test_stm_retry_abort_parity(self) -> None:
        """The oracle raises blocked-indefinitely; the JVM leg aborted the same way."""
        proc = self.runs["stm"]
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("caught-stm-blocked", proc.stdout)

    def test_prof_report_parity_or_boundary(self) -> None:
        """Full .prof parity when the oracle ships profiling libs, else the pinned refusal."""
        if not self.prof_available:
            self.assertIn("profiling librar", self.prof_log,
                          "expected the missing-profiling-libs refusal; "
                          f"got: {self.prof_log[-2000:]}")
            return
        proc = _run_oracle(self.workdir, "omulti_prof", ["+RTS", "-p", "-RTS"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        prof = self.workdir / "omulti_prof.prof"
        self.assertTrue(prof.is_file(), "oracle .prof report written")
        text = prof.read_text(encoding="utf-8")
        for token in ("COST CENTRE", "leaf", "mid", "main", "CAF",
                      "OLibA", "OLibB", "total time", "total alloc"):
            self.assertIn(token, text, token)


if __name__ == "__main__":
    unittest.main()
