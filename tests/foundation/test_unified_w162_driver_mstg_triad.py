# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B5 (unified:driver-mstg-leg).

The Phase-B4 driver executed every ``UnifiedDriverPlan`` in-process,
but compile jobs stopped at their binding receipt: no driver-owned
stage verified real multi-module ``.mstg`` inputs per target leg, so
JVM/CLR/WasmGC/LLVM selection had no in-process compile/emit leg with
capability and diagnostic handling short of spawning an external
compiler. The fix lands the driver-owned Phase-B5 leg stage without
touching ``native-hs/ghcd/``, ``native-hs/codegen/``, or
``native-hs/native-cli/``: ``native-hs/driver/InTreeMstgPipeline.hs``
gains ``MstgInput`` / ``LegArtifact`` / ``verifyMstgForLeg`` (per-leg
verification of a multi-module unit: capability gate, fail-closed
input diagnostics, deterministic artifact), ``compileMstgPlan``
(wiring a planned compile job to its leg, refusing serve plans), and
``renderLegArtifact`` plus the ``mstgLegSelfCheck`` receipt, all
documented by the new ``Note [Unified driver MSTG leg
verification]``. ``native-hs/driver/Main.hs`` stays byte-identical:
the committed Phase-B3/B4 lane gates keep building it under its
``-i DRIVER``-only closure with ``-Wall -Werror``. Selection,
verification, rendering, and self-check rows stay pure and total and
delegate to no external process (INV-COMP-006); one registry serves
every surface (INV-COMP-007).

Regression: the exact pre-fix contracts keep holding. The plan,
route, execution, and render folds keep their outcomes byte-for-byte
(the 10-row ``driverSelfCheck`` keeps its names and passes); the
linkmeta ``decode``/``roundtrip`` lanes stay byte-identical and the
refusal path keeps its exact usage, ``backend:``, and ``plan:``
lines; the driver entry still typechecks under its ``-i DRIVER``-only
closure. Pre-fix, the triad probe below does not build at all (its
``InTreeMstgPipeline`` import has no providing module for the leg
stage); post-fix it is green.

Positive (+): valid shapes verify end to end through the real
compiled modules. All five legs verify the shared two-module sample
(JVM/CLR/WasmGC/LLVM object formats and emission capabilities from
the shared registry); a three-module ``LibA -> LibB -> Main`` unit
verifies with its exact roster, declaration count, and byte estimate;
artifacts render byte-exact lines; ``compileMstgPlan`` wires planned
compile jobs (including the JVM default) to their own leg; the
8-row ``mstgLegSelfCheck`` passes; every leg serves
in-process lowering.

Negative (-): malformed shapes fail closed and deterministically. An
empty unit, an empty module name, a declaration-free module, an empty
declaration, duplicate modules, and duplicate declarations within and
across modules each refuse with the exact diagnostic naming the
offender; serve plans refuse leg verification (``lsp`` and seeded
``mcp`` spellings); the dispatch path contains no process delegation
and no Python interpreter dependency; the B5 identifiers appear only
in ``InTreeMstgPipeline.hs``, never in the untouched siblings.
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
DRIVER = ROOT / "native-hs" / "driver"
DRIVER_MAIN = DRIVER / "Main.hs"
DRIVER_EXEC = DRIVER / "InTreeMstgPipeline.hs"

PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]

HARNESS_MAIN = r"""
module Main (main) where

import Data.Either (isRight)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GHC.Driver.Daemon
  ( DaemonMode (..)
  , ghcdHealth
  , ghcdVersion
  )
import UnifiedBackend
  ( BackendCapability (..)
  , UnifiedBackend (..)
  , allBackends
  , backendCapabilityName
  , defaultBackend
  , emissionCapabilityOf
  , selectBackend
  , supportsCapability
  )
import UnifiedCli
  ( CompilerJob (..)
  , UnifiedDriverPlan (..)
  , planUnifiedDriver
  , renderDriverPlan
  )
import InTreeMstgPipeline
  ( DriverExecution (..)
  , LegArtifact (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  , compileMstgPlan
  , describeDriverExecution
  , driverSelfCheck
  , executionOf
  , mstgLegSelfCheck
  , renderLegArtifact
  , renderSelfCheck
  , verifyMstgForLeg
  )

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

sampleTwo :: [MstgInput]
sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]

sampleThree :: [MstgInput]
sampleThree =
  [MstgInput "LibA" ["f"], MstgInput "LibB" ["g", "h"], MstgInput "Main" ["main"]]

main :: IO ()
main = do
  -- regression: the Phase-B3/B4 contracts keep holding byte-for-byte
  -- under the new leg stage.
  r01 <- check "plan-daemon-lsp-preserved"
    (planUnifiedDriver ["--lsp"] == Right (PlanServeDaemon DaemonLsp))
  r02 <- check "plan-job-default-preserved"
    (planUnifiedDriver ["--make", "Foo.hs"]
      == Right (PlanCompileJob (CompilerJob defaultBackend ["--make", "Foo.hs"])))
  r03 <- check "plan-nocode-clr-refuses-preserved"
    (planUnifiedDriver ["-fno-code", "-fclr", "Foo.hs"]
      /= Right (PlanCompileJob (CompilerJob BackendClr ["-fno-code", "-fclr", "Foo.hs"])))
  r04 <- check "render-serve-lsp-bytes"
    (renderDriverPlan (PlanServeDaemon DaemonLsp) == "serve lsp in-process")
  r05 <- check "version-identity" (ghcdVersion == "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)")
  r06 <- check "health-bytes"
    (ghcdHealth == "ghcd health: ok (lsp dap mcp)")
  r07 <- check "conflict-message-bytes"
    (selectBackend ["-fjvm", "-fllvm"] == Left "conflicting backends: -fjvm and -fllvm")
  r08 <- check "exec-describe-preserved"
    (describeDriverExecution ["--lsp"] == "exec: serve lsp in-process (linked resident)")
  r09 <- check "exec-fold-preserved"
    (executionOf (PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"]))
      == LowerLeg (CompilerJob BackendJvm ["--make", "Foo.hs"]))
  r10 <- check "selfcheck-preserved"
    (length driverSelfCheck == 10 && all sciPassed driverSelfCheck)
  -- positive: the leg stage verifies real multi-module units.
  p01 <- check "leg-jvm-sample"
    (verifyMstgForLeg BackendJvm sampleTwo
      == Right (LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14))
  p02 <- check "leg-clr-sample"
    (verifyMstgForLeg BackendClr sampleTwo
      == Right (LegArtifact BackendClr ["LibA", "Main"] 3 "CLR assembly (.dll)" "clr-assembly" 14))
  p03 <- check "leg-wasmgc-sample"
    (verifyMstgForLeg BackendWasmGc sampleTwo
      == Right (LegArtifact BackendWasmGc ["LibA", "Main"] 3 "WasmGC module (.wasm)" "wasm-module" 14))
  p04 <- check "leg-llvm-sample"
    (verifyMstgForLeg BackendLlvm sampleTwo
      == Right (LegArtifact BackendLlvm ["LibA", "Main"] 3 "native object via LLVM (.o)" "native-object" 14))
  p05 <- check "leg-asm-sample"
    (verifyMstgForLeg BackendAsm sampleTwo
      == Right (LegArtifact BackendAsm ["LibA", "Main"] 3 "native object via NCG (.o)" "native-object" 14))
  p06 <- check "leg-three-modules"
    (verifyMstgForLeg BackendJvm sampleThree
      == Right (LegArtifact BackendJvm ["LibA", "LibB", "Main"] 4 "JVM bytecode in .jar" "jvm-bytecode" 19))
  p07 <- check "render-leg-jvm"
    (renderLegArtifact (LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14)
      == "leg: -fjvm [jvm-bytecode] modules=2 decls=3 bytes=14 (JVM bytecode in .jar)")
  p08 <- check "render-leg-clr-three"
    (renderLegArtifact (LegArtifact BackendClr ["LibA", "LibB", "Main"] 4 "CLR assembly (.dll)" "clr-assembly" 19)
      == "leg: -fclr [clr-assembly] modules=3 decls=4 bytes=19 (CLR assembly (.dll))")
  p09 <- check "render-leg-wasmgc-three"
    (renderLegArtifact (LegArtifact BackendWasmGc ["LibA", "LibB", "Main"] 4 "WasmGC module (.wasm)" "wasm-module" 19)
      == "leg: -fwasmgc [wasm-module] modules=3 decls=4 bytes=19 (WasmGC module (.wasm))")
  p10 <- check "render-leg-llvm-three"
    (renderLegArtifact (LegArtifact BackendLlvm ["LibA", "LibB", "Main"] 4 "native object via LLVM (.o)" "native-object" 19)
      == "leg: -fllvm [native-object] modules=3 decls=4 bytes=19 (native object via LLVM (.o))")
  p11 <- check "render-leg-asm-three"
    (renderLegArtifact (LegArtifact BackendAsm ["LibA", "LibB", "Main"] 4 "native object via NCG (.o)" "native-object" 19)
      == "leg: -fasm [native-object] modules=3 decls=4 bytes=19 (native object via NCG (.o))")
  p12 <- check "plan-wires-leg"
    (compileMstgPlan (PlanCompileJob (CompilerJob BackendWasmGc ["-fwasmgc", "Foo.hs"])) sampleTwo
      == verifyMstgForLeg BackendWasmGc sampleTwo)
  p13 <- check "plan-wires-default-leg"
    (compileMstgPlan (PlanCompileJob (CompilerJob defaultBackend ["--make", "Foo.hs"])) sampleThree
      == verifyMstgForLeg defaultBackend sampleThree)
  p14 <- check "leg-selfcheck-all-ok" (all sciPassed mstgLegSelfCheck)
  p15 <- check "leg-selfcheck-row-count" (length mstgLegSelfCheck == 8)
  p16 <- check "leg-selfcheck-names"
    (map sciName mstgLegSelfCheck
      == ["legs-verify-sample", "artifact-fields-jvm", "render-leg-jvm"
        , "plan-wires-leg", "plan-serve-refuses", "empty-inputs-refuse"
        , "duplicate-module-refuses", "duplicate-decl-refuses"])
  p17 <- check "leg-selfcheck-render-ok"
    (renderSelfCheck [SelfCheckItem "legs-verify-sample" True] == ["self-check: legs-verify-sample ok"])
  p18 <- check "caps-admit-all-legs"
    (all (\backend -> supportsCapability backend CapInProcessLowering) allBackends
      && map (backendCapabilityName . emissionCapabilityOf) allBackends
        == ["native-object", "clr-assembly", "jvm-bytecode", "native-object", "wasm-module"])
  -- negative: malformed units and serve plans refuse fail-closed.
  n01 <- check "refuse-empty-inputs"
    (verifyMstgForLeg BackendJvm [] == Left "mstg: no input modules")
  n02 <- check "refuse-empty-name"
    (verifyMstgForLeg BackendJvm [MstgInput "" ["f"]] == Left "mstg: module with empty name")
  n03 <- check "refuse-no-decls"
    (verifyMstgForLeg BackendJvm [MstgInput "Main" []] == Left "mstg: module Main has no declarations")
  n04 <- check "refuse-empty-decl"
    (verifyMstgForLeg BackendJvm [MstgInput "Main" ["main", ""]]
      == Left "mstg: module Main has an empty declaration")
  n05 <- check "refuse-dup-module"
    (verifyMstgForLeg BackendJvm [MstgInput "LibA" ["f"], MstgInput "LibA" ["g"]]
      == Left "mstg: duplicate module LibA")
  n06 <- check "refuse-dup-decl-module"
    (verifyMstgForLeg BackendJvm [MstgInput "LibA" ["f", "f"]]
      == Left "mstg: duplicate declaration f in module LibA")
  n07 <- check "refuse-dup-decl-cross"
    (verifyMstgForLeg BackendLlvm [MstgInput "LibA" ["f"], MstgInput "Main" ["f"]]
      == Left "mstg: duplicate declaration f in modules LibA and Main")
  n08 <- check "refuse-serve-plan"
    (compileMstgPlan (PlanServeDaemon DaemonLsp) sampleTwo
      == Left "mstg: plan serves lsp in-process; no compilation to verify")
  n09 <- check "refuse-serve-mcp-plan"
    (compileMstgPlan (PlanServeDaemon (DaemonMcp ["A.hs"])) sampleTwo
      == Left "mstg: plan serves mcp --seed A.hs in-process; no compilation to verify")
  n10 <- check "nocode-default-still-verifies"
    (isRight (verifyMstgForLeg defaultBackend [MstgInput "Main" ["main"]]))
  putStrLn (renderLegArtifact (LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14))
  let oks = [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10
            ,p01, p02, p03, p04, p05, p06, p07, p08, p09, p10, p11, p12, p13, p14, p15, p16, p17, p18
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10]
      total = length oks
      bad = length (filter not oks)
  putStrLn ("assertions: " ++ show total)
  putStrLn ("failures: " ++ show bad)
  putStrLn "skips: 0"
  if bad == 0 then return () else exitFailure
"""


def _find_ghc() -> str:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_DEFAULT, "ghc"):
        if cand and shutil.which(cand):
            return cand
    raise unittest.SkipTest("pinned GHC 9.14 not found")


def _run(args: list[str], timeout: int,
         cwd: Path | None = None) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(args, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=timeout, check=False,
                          cwd=None if cwd is None else str(cwd))


def _code_lines(path: Path) -> list[str]:
    """Lines that are not full-line ``--`` comments (doc prose may name
    the removed dependency without depending on it)."""
    out = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.lstrip().startswith("--"):
            continue
        out.append(line)
    return out


def _macos_sdkroot() -> str | None:
    try:
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            capture_output=True, text=True, timeout=30,
        )
    except OSError:
        proc = None
    if proc is not None and proc.returncode == 0 and proc.stdout.strip():
        return proc.stdout.strip()
    for candidate in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(candidate).is_dir():
            return candidate
    return None


class _Built:
    probe_output: str | None = None
    linkmeta: Path | None = None


def _ensure_probe(ghc: str, tmp: Path) -> str:
    if _Built.probe_output is not None:
        return _Built.probe_output
    (tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
    outdir = tmp / "obj"
    outdir.mkdir(parents=True, exist_ok=True)
    probe = tmp / "probe"
    build = _run(
        [ghc, "--make", *STRICT_FLAGS,
         "-inative-hs/ghcd", "-inative-hs/driver",
         str(tmp / "Main.hs"),
         "-outputdir", str(outdir), "-o", str(probe)],
        timeout=300, cwd=ROOT,
    )
    if build.returncode != 0:
        raise AssertionError(
            "unified Phase-B5 probe build failed:\n"
            + build.stderr.decode("utf-8", "replace")[-4000:]
        )
    proc = _run([str(probe)], timeout=120)
    text = proc.stdout.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "unified Phase-B5 probe failed:\n" + text[-4000:]
            + proc.stderr.decode("utf-8", "replace")[-2000:]
        )
    _Built.probe_output = text
    return text


def _ensure_linkmeta(ghc: str, tmp: Path) -> Path:
    if _Built.linkmeta is not None and _Built.linkmeta.exists():
        return _Built.linkmeta
    objdir = tmp / "linkmeta-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "linkmeta"
    env = dict(os.environ)
    sdk = _macos_sdkroot()
    if sdk is not None:
        env["SDKROOT"] = sdk
    build = subprocess.run(
        [ghc, "--make", "-Wall", "-Werror", "-j2",
         "-i" + str(DRIVER),
         "-outputdir", str(objdir),
         "-o", str(binary), str(DRIVER_MAIN)],
        capture_output=True, text=True, timeout=280,
        cwd=str(ROOT), env=env,
    )
    if build.returncode != 0:
        raise AssertionError(
            "unified Phase-B5 linkmeta build failed:\n" + build.stderr[-4000:]
        )
    _Built.linkmeta = binary
    return binary


FIXTURE = DRIVER / "fixtures-link-metadata" / "Main.link.json"

B5_IDENTIFIERS = (
    "MstgInput", "LegArtifact", "verifyMstgForLeg", "compileMstgPlan",
    "renderLegArtifact", "mstgLegSelfCheck",
)


class UnifiedW162DriverMstgTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w162-b5-"))
        cls.output = _ensure_probe(cls.ghc, cls.tmp)
        cls.linkmeta = _ensure_linkmeta(cls.ghc, cls.tmp)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression leg -------------------------------------------------
    def test_regression_probe_green(self) -> None:
        m_assert = re.search(r"^assertions: (\d+)", self.output, re.M)
        m_fail = re.search(r"^failures: (\d+)", self.output, re.M)
        m_skip = re.search(r"^skips: (\d+)", self.output, re.M)
        self.assertIsNotNone(m_assert, "probe did not report assertions")
        self.assertIsNotNone(m_fail, "probe did not report failures")
        self.assertIsNotNone(m_skip, "probe did not report skips")
        assert m_assert and m_fail and m_skip
        self.assertEqual(int(m_assert.group(1)), 38)
        self.assertEqual(int(m_fail.group(1)), 0)
        self.assertEqual(int(m_skip.group(1)), 0)

    def test_regression_phase_b3_b4_contracts_preserved(self) -> None:
        """The Phase-B3/B4 plan/execution folds keep their exact
        outcomes under the new leg stage."""
        for name in ("plan-daemon-lsp-preserved",
                     "plan-job-default-preserved",
                     "plan-nocode-clr-refuses-preserved",
                     "render-serve-lsp-bytes",
                     "version-identity", "health-bytes",
                     "conflict-message-bytes",
                     "exec-describe-preserved",
                     "exec-fold-preserved",
                     "selfcheck-preserved"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_regression_linkmeta_bytes_preserved(self) -> None:
        """The linkmeta lanes stay byte-identical: decode prints the
        pinned summary and roundtrip reproduces the fixture exactly."""
        decoded = subprocess.run(
            [str(self.linkmeta), "decode", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(decoded.returncode, 0,
                         "decode failed:\n" + decoded.stderr[-2000:])
        self.assertIn("format: ghc-jvm-link version 2", decoded.stdout)
        rounded = subprocess.run(
            [str(self.linkmeta), "roundtrip", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(rounded.returncode, 0,
                         "roundtrip failed:\n" + rounded.stderr[-2000:])
        self.assertEqual(rounded.stdout,
                         FIXTURE.read_text(encoding="utf-8"))

    def test_regression_linkmeta_refusal_lines(self) -> None:
        """Non-linkmeta compiler argv still refuses nonzero with the
        exact Phase-B2/B3 usage, ``backend:``, and ``plan:`` lines."""
        bad = subprocess.run(
            [str(self.linkmeta), "frobnicate", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(bad.returncode, 0)
        self.assertIn("usage:", bad.stderr)
        self.assertIn("backend: -fjvm (JVM bytecode in .jar)", bad.stderr)
        self.assertIn(
            "plan: compile -fjvm (JVM bytecode in .jar) [jvm-bytecode]",
            bad.stderr)
        single = subprocess.run(
            [str(self.linkmeta), "-fllvm"],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(single.returncode, 0)
        self.assertIn("backend: -fllvm (native object via LLVM (.o))",
                      single.stderr)
        self.assertIn(
            "plan: compile -fllvm (native object via LLVM (.o))",
            single.stderr)
        conflict = subprocess.run(
            [str(self.linkmeta), "-fjvm", "-fllvm"],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(conflict.returncode, 0)
        self.assertIn("conflicting backends: -fjvm and -fllvm",
                      conflict.stderr)
        self.assertIn("plan: refuse: conflicting backends: -fjvm and -fllvm",
                      conflict.stderr)

    # -- positive (+) leg ------------------------------------------------
    def test_positive_leg_verification(self) -> None:
        for name in ("leg-jvm-sample", "leg-clr-sample",
                     "leg-wasmgc-sample", "leg-llvm-sample",
                     "leg-asm-sample", "leg-three-modules"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_leg_rendering(self) -> None:
        for name in ("render-leg-jvm", "render-leg-clr-three",
                     "render-leg-wasmgc-three", "render-leg-llvm-three",
                     "render-leg-asm-three",
                     "plan-wires-leg", "plan-wires-default-leg",
                     "leg-selfcheck-all-ok",
                     "leg-selfcheck-row-count", "leg-selfcheck-names",
                     "leg-selfcheck-render-ok", "caps-admit-all-legs"):
            self.assertIn(f"[PASS] {name}", self.output)
        self.assertIn(
            "leg: -fjvm [jvm-bytecode] modules=2 decls=3 bytes=14 "
            "(JVM bytecode in .jar)",
            self.output)

    def test_positive_note_defined_once(self) -> None:
        """Both driver Notes live exactly once in
        ``InTreeMstgPipeline`` and are never redefined by sibling
        owned files; every ``See Note`` reference resolves to one
        definition."""
        exec_src = DRIVER_EXEC.read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified driver in-process execution\]",
                           exec_src, re.M)), 1)
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified driver MSTG leg verification\]",
                           exec_src, re.M)), 1)
        for path in (DRIVER / "UnifiedBackend.hs",
                     DRIVER / "UnifiedCli.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            self.assertNotRegex(
                src, r"^-- Note \[Unified driver in-process execution\]",
                f"{path.name} redefines the execution Note")
            self.assertNotRegex(
                src, r"^-- Note \[Unified driver MSTG leg verification\]",
                f"{path.name} redefines the leg Note")

    def test_positive_lane_gate_compiles(self) -> None:
        """The driver entry still typechecks under its ``-i DRIVER``
        closure with ``-Wall -Werror``: no daemon-contract import
        leaks into the linkmeta lane."""
        ghc = self.ghc
        with tempfile.TemporaryDirectory() as tmp:
            objdir = Path(tmp) / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            probe = _run(
                [ghc, "-fno-code", "-Wall", "-Werror", "-j2",
                 "-i" + str(DRIVER),
                 "-outputdir", str(objdir), str(DRIVER_MAIN)],
                timeout=280, cwd=ROOT,
            )
            self.assertEqual(probe.returncode, 0,
                             "driver Main lane gate failed:\n"
                             + probe.stderr.decode("utf-8",
                                                   "replace")[-4000:])

    # -- negative (-) leg -------------------------------------------------
    def test_negative_leg_refuses_closed(self) -> None:
        for name in ("refuse-empty-inputs", "refuse-empty-name",
                     "refuse-no-decls", "refuse-empty-decl",
                     "refuse-dup-module", "refuse-dup-decl-module",
                     "refuse-dup-decl-cross",
                     "refuse-serve-plan", "refuse-serve-mcp-plan",
                     "nocode-default-still-verifies"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_negative_no_spawn_in_dispatch_path(self) -> None:
        """The leg stage is structural: no process delegation or
        Python interpreter dependency in the dispatch code
        (comments excluded)."""
        code = "\n".join(_code_lines(DRIVER_EXEC))
        self.assertNotRegex(code, r"(?m)^import System\.Process",
                            "InTreeMstgPipeline delegates to processes")
        for token in ("createProcess", "readProcess", "callProcess",
                      "spawnProcess", "readCreateProcess", "callCommand",
                      "spawnCommand", "subprocess", "System.Process"):
            self.assertNotIn(token.lower(), code.lower(),
                             f"InTreeMstgPipeline references {token}")
        self.assertNotIn("python", code.lower(),
                         "InTreeMstgPipeline references a Python interpreter")

    def test_negative_slice_stays_in_owned_module(self) -> None:
        """The B5 leg identifiers live only in
        ``InTreeMstgPipeline.hs``: the untouched siblings keep their
        Phase-B3/B4 contracts byte-identical."""
        for path in (DRIVER / "UnifiedBackend.hs",
                     DRIVER / "UnifiedCli.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            for token in B5_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{path.name} carries B5 identifier {token}")


if __name__ == "__main__":
    unittest.main()

