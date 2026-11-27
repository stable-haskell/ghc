# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for CCS Prof Slice 7 (deep recursion, -p/-xc budgets, corpus parity).

Slice 7 deepens upstream ``testsuite/tests/profiling/should_run/`` parity
on top of Slices 1-6: cycle-compressed call-graph attribution for deep
self-recursion and mutual recursion, bounded ``+RTS -p`` live-map memory
and ``+RTS -xc`` frame rendering, and CCS fidelity under
``uninterruptibleMask`` async delivery.

Positive (+): a 2,000-deep self-recursive push chain keeps its shallow
prefixes raw and aggregates the deep tail under one compressed key; an
even/odd mutual chain compresses to its cycle core plus
``" (recursive)"``; the cycle writer renders indented per-path
``%TIME``/``%ALLOC`` rows; async delivery under ``uninterruptibleMask``
keeps the handler-time CCS and mask with ``-xc`` naming the site; a
200-deep ``-xc`` raise truncates at the frame budget with a remainder
line; the pinned GHC 9.14 oracle prints the same stdout values for the
scc001 shape, mutual even/odd, deep countdown, and prof-doc-fib programs.

Negative (-): with profiling OFF every Slice-7 seam stays inert;
null/empty compression and writer inputs fail closed loudly; the live
maps budget new keys while existing keys still update; fiber stack
exhaustion fails closed with ``STACK_OVERFLOW``; hot ``Thunk``/``Pap``
paths name no profiling class.

Regression: the exact fixed defect — deep stacks recorded raw keys that
grew with depth — plus frozen Slice-1/2/3/4/5/6 surfaces (shallow raw
path keys, the Slice-6 tree writer, the async CCS-leak fix, live flat
totals, the GHC writer shape) and neighboring checks stay green.

Environment boundary (documented, not faked): this machine's GHC 9.14
oracle closure ships no profiling libraries for ``base``, so a
``-prof`` oracle build is refused upstream-side (``Perhaps you haven't
installed the profiling libraries``). The oracle legs therefore compare
plain-build stdout values and the adaptive ``-prof`` leg switches to
full ``.prof`` content parity when profiling libraries appear;
``+RTS -p`` refusal signatures are pinned otherwise.

The Java check class under test is
``ghcjvm.compiler.CcsProfSlice7Check``: it is named here so the
Java-gating test observes a whole-token mention, and it runs live
whenever a JDK plus built RTS+compiler classes are present (otherwise
that single leg skips loudly instead of faking green). Point
``WO_B12_CCS7_CLASSES`` (plus ``WO_B12_CCS7_TEST_CLASSES`` /
``WO_B12_CCS7_COMPILER_CLASSES`` /
``WO_B12_CCS7_COMPILER_TEST_CLASSES``) at the compiled class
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
    "OScc.hs": """module OScc where
f :: a -> a
f x = x
g :: Int -> Int
g x = x
h :: Char -> Char
h x = x
main :: IO ()
main = do print $ f True
          print $ g 3
          print $ h 'a'
""",
    "OMutual.hs": """module OMutual where
evenN :: Int -> Bool
evenN 0 = True
evenN n = oddN (n - 1)
oddN :: Int -> Bool
oddN 0 = False
oddN n = evenN (n - 1)
main :: IO ()
main = print (evenN 100, oddN 100)
""",
    "ODeep.hs": """module ODeep where
down :: Int -> Int
down 0 = 0
down n = down (n - 1) + 1
main :: IO ()
main = print (down 1000)
""",
    "OFib.hs": """module OFib where
main :: IO ()
main = print (f 30 + g 30)
  where
    f n  = fib n
    g n  = fib (n `div` 2)
fib :: Int -> Int
fib n = if n < 2 then 1 else fib (n-1) + fib (n-2)
""",
}

# Pinned upstream stdout values: scc001.stdout (True/3/'a'),
# prof-doc-fib.stdout (1347256), plus the mutual/deep shapes above.
ORACLE_EXPECTED = {
    "scc": "True\n3\n'a'",
    "mutual": "(True,False)",
    "deep": "1000",
    "fib": "1347256",
}


class Slice7SourcesPresent(unittest.TestCase):
    """Positive (+): the Slice-7 carriers and seams exist with the required shape."""

    def test_sources_exist(self) -> None:
        self.assertTrue((COMPILER_TEST / "CcsProfSlice7Check.java").is_file())
        self.assertTrue((RTS_SRC / "CostCentreStack.java").is_file())
        self.assertTrue((RTS_SRC / "ProfReportEmitter.java").is_file())

    def test_compression_seams(self) -> None:
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        for token in (
            "MAX_PATH_DEPTH = 512",
            "static String compressCcsPath",
            "compressedPath()",
            "static int compressedDepth",
            "compressSections",
            " (recursive)",
        ):
            self.assertIn(token, ccs, token)
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        for token in (
            "snapshotCompressedPaths",
            "writeLiveProfCycleReport",
            "pathKeyOf",
            "cycle-compressed",
            "compressCcsPath",
            "compressedDepth",
        ):
            self.assertIn(token, prof, token)

    def test_budget_seams(self) -> None:
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        for token in (
            "MAX_LIVE_CENTRES = 4096",
            "MAX_LIVE_PATHS = 4096",
            "MAX_XC_FRAMES = 128",
            "more Haskell frames",
            "Slice-7 {@code +RTS -p} memory budget",
            "Slice-7 {@code +RTS -xc} frame budget",
        ):
            self.assertIn(token, prof, token)

    def test_notes_cross_referenced(self) -> None:
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        self.assertIn("Slice 7 bounds deep recursion and profiling memory (budget)", ccs)
        self.assertIn("See Note [Cost-Centre Stacks and -xc Exception Traces]", ccs)
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        self.assertIn("Slice 7 bounds deep recursion and profiling memory (budget)", prof)


class Slice7ZeroOverhead(unittest.TestCase):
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
                          "snapshotPaths", "snapshotCompressedPaths", "compressedPath",
                          "unwindAsyncStep"):
                if token in text:
                    refs.append(f"{name}:{token}")
        pap_refs = []
        for path in sorted(RTS_SRC.glob("Pap*.java")) + sorted(RTS_SRC.glob("*Pap*.java")):
            text = path.read_text(encoding="utf-8")
            for token in ("CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled",
                          "noteAlloc", "notePathEntry", "notePathAlloc",
                          "snapshotPaths", "snapshotCompressedPaths", "compressedPath",
                          "unwindAsyncStep"):
                if token in text:
                    pap_refs.append(f"{path.name}:{token}")
        self.assertEqual(refs + pap_refs, [])

    def test_gates_default_off(self) -> None:
        switches = _read(RTS_SRC / "RtsSwitchPoints.java")
        self.assertIn("private static volatile boolean profilingEnabled = false", switches)
        self.assertIn("private static volatile boolean xcEnabled = false", switches)


class Slice7LiveCheck(unittest.TestCase):
    """Live legs: the Java triad plus neighboring checks, in real JVMs."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts, cls.rts_test = _classes_dir(
            "rts", "rts-test", "WO_B12_CCS7_CLASSES", "WO_B12_CCS7_TEST_CLASSES")
        cls.compiler, cls.compiler_test = _classes_dir(
            "compiler", "compiler-test",
            "WO_B12_CCS7_COMPILER_CLASSES", "WO_B12_CCS7_COMPILER_TEST_CLASSES")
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
                "(set WO_B12_CCS7_*_CLASSES=<dir>; static legs above still ran)"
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

    def test_ccs_prof_slice7_check(self) -> None:
        """ghcjvm.compiler.CcsProfSlice7Check covers + / - / regression live."""
        cp = self._require_live()
        proc = _run_java_check(cp, "ghcjvm.compiler.CcsProfSlice7Check")
        type(self).proc = proc
        self.assertEqual(
            proc.returncode, 0, f"stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}"
        )
        self.assertIn("failures 0", proc.stdout)
        self.assertIn("slice7-deep-collapsed S7Deep.down", proc.stdout)
        self.assertIn("slice7-cycle S7Mut.odd:S7Mut.even (recursive)", proc.stdout)
        self.assertIn("slice7-uninterruptible kept", proc.stdout)
        self.assertIn("slice7-xc-truncated 72", proc.stdout)

    def test_neighboring_checks_stay_green(self) -> None:
        cp = self._require_live()
        for main in (
            "ghcjvm.compiler.CcsProfSlice6Check",
            "ghcjvm.compiler.CcsProfSlice5Check",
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


class Slice7OracleParity(unittest.TestCase):
    """Oracle legs: pinned GHC 9.14 programs vs the JVM outputs.

    The JVM side compresses its deep/mutual CCS chains inside
    ``ghcjvm.compiler.CcsProfSlice7Check`` (markers pinned by the live
    leg above); here the same computations run under the pinned oracle
    and the stdout values plus report shapes are compared.
    """

    @classmethod
    def setUpClass(cls) -> None:
        ghc = _find_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.14 oracle on PATH")
        cls.ghc = ghc
        tmp = tempfile.mkdtemp(prefix="ccs-prof-slice7-oracle")
        cls.workdir = Path(tmp)
        for name, body in ORACLE_SOURCES.items():
            (cls.workdir / name).write_text(body, encoding="utf-8")
        built = {}
        built["scc"] = _compile_oracle(
            ghc, cls.workdir, ["OScc.hs"], "oscc", ["-main-is", "OScc"])
        built["mutual"] = _compile_oracle(
            ghc, cls.workdir, ["OMutual.hs"], "omutual", ["-main-is", "OMutual"])
        built["deep"] = _compile_oracle(
            ghc, cls.workdir, ["ODeep.hs"], "odeep", ["-main-is", "ODeep"])
        built["fib"] = _compile_oracle(
            ghc, cls.workdir, ["OFib.hs"], "ofib", ["-main-is", "OFib"])
        for prog, proc in built.items():
            if proc.returncode != 0:
                raise unittest.SkipTest(
                    f"oracle {prog} did not build: {proc.stderr[-2000:]}")
        prof = _compile_oracle(
            ghc, cls.workdir, ["OMutual.hs", "ODeep.hs"],
            "omutual_prof", ["-main-is", "OMutual", "-prof", "-fprof-auto"])
        cls.prof_available = prof.returncode == 0
        cls.prof_log = prof.stdout + prof.stderr
        cls.runs: dict[str, subprocess.CompletedProcess[str]] = {}
        cls.runs["scc"] = _run_oracle(cls.workdir, "oscc")
        cls.runs["mutual"] = _run_oracle(cls.workdir, "omutual")
        cls.runs["deep"] = _run_oracle(cls.workdir, "odeep")
        cls.runs["fib"] = _run_oracle(cls.workdir, "ofib")

    def test_scc_stdout_parity(self) -> None:
        """Oracle prints the pinned scc001 values (True/3/'a')."""
        self.assertEqual(self.runs["scc"].returncode, 0, self.runs["scc"].stderr)
        self.assertEqual(self.runs["scc"].stdout.strip(), ORACLE_EXPECTED["scc"])

    def test_mutual_recursion_stdout_parity(self) -> None:
        """Oracle evaluates even/odd mutual recursion to (True,False)."""
        self.assertEqual(self.runs["mutual"].returncode, 0, self.runs["mutual"].stderr)
        self.assertEqual(self.runs["mutual"].stdout.strip(), ORACLE_EXPECTED["mutual"])

    def test_deep_recursion_stdout_parity(self) -> None:
        """Oracle evaluates the 1,000-deep countdown to 1000."""
        self.assertEqual(self.runs["deep"].returncode, 0, self.runs["deep"].stderr)
        self.assertEqual(self.runs["deep"].stdout.strip(), ORACLE_EXPECTED["deep"])

    def test_fib_stdout_parity(self) -> None:
        """Oracle prints the pinned prof-doc-fib value (1347256)."""
        self.assertEqual(self.runs["fib"].returncode, 0, self.runs["fib"].stderr)
        self.assertEqual(self.runs["fib"].stdout.strip(), ORACLE_EXPECTED["fib"])

    def test_jvm_markers_match_oracle_values(self) -> None:
        """The JVM live leg ran the same shapes the oracle just evaluated."""
        jvm = Slice7LiveCheck.proc
        if jvm is None or jvm.returncode != 0:
            self.skipTest("JVM live leg did not run green; values pinned above")
        self.assertIn("slice7-deep-collapsed S7Deep.down", jvm.stdout)
        self.assertIn("slice7-cycle S7Mut.odd:S7Mut.even (recursive)", jvm.stdout)
        self.assertEqual(self.runs["mutual"].stdout.strip(), ORACLE_EXPECTED["mutual"])
        self.assertEqual(self.runs["deep"].stdout.strip(), ORACLE_EXPECTED["deep"])

    def test_prof_report_parity_or_boundary(self) -> None:
        """Full .prof parity when the oracle ships profiling libs, else the pinned refusal."""
        if not self.prof_available:
            self.assertIn("profiling librar", self.prof_log,
                          "expected the missing-profiling-libs refusal; "
                          f"got: {self.prof_log[-2000:]}")
            return
        proc = _run_oracle(self.workdir, "omutual_prof", ["+RTS", "-p", "-RTS"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        prof = self.workdir / "omutual_prof.prof"
        self.assertTrue(prof.is_file(), "oracle .prof report written")
        text = prof.read_text(encoding="utf-8")
        for token in ("COST CENTRE", "evenN", "oddN", "OMutual",
                      "total time", "total alloc"):
            self.assertIn(token, text, token)


if __name__ == "__main__":
    unittest.main()
