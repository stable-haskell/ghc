# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B6 (unified:driver-emit).

The Phase-B5 driver verified real multi-module ``.mstg`` inputs per
target leg (``verifyMstgForLeg`` / ``compileMstgPlan``), but nothing
bridged a planned compile job to a checked emission receipt: no
driver-owned fold re-validated the capability edge on the execution
path (a hand-built ``-fno-code``-with-explicit-leg job had no
in-process refusal below the plan fold), no receipt type carried the
verified artifact beside its deterministic render line, and
multi-module dependency ordering (dependencies before dependents) had
no in-process verification at all. The fix lands the driver-owned
Phase-B6 checked emission bridge without touching
``native-hs/ghcd/``, ``native-hs/codegen/``, or
``native-hs/native-cli/``: ``native-hs/driver/InTreeMstgPipeline.hs``
gains ``DriverEmission`` / ``executeDriverPlan`` (capability
re-validation plus leg verification to a deterministic emission
receipt) / ``renderDriverEmission`` / ``verifyMstgOrder`` (fail-closed
dependency ordering over the module roster) /
``executeDriverPlanOrdered`` (emission wired to ordering) plus the
``driverEmitSelfCheck`` receipt, all documented by the new ``Note
[Unified driver checked emission]``. ``native-hs/driver/Main.hs``
stays byte-identical: the committed Phase-B3/B4 lane gates keep
building it under its ``-i DRIVER``-only closure with ``-Wall
-Werror``. Selection, verification, ordering, rendering, and
self-check rows stay pure and total and delegate to no external
process (INV-COMP-006); one registry serves every surface
(INV-COMP-007).

Regression: the exact pre-fix contracts keep holding. The plan,
route, execution, render, and leg-verification folds keep their
outcomes byte-for-byte (the 10-row ``driverSelfCheck`` and the 8-row
``mstgLegSelfCheck`` keep their names and passes); the linkmeta
``decode``/``roundtrip`` lanes stay byte-identical and the refusal
path keeps its exact usage, ``backend:``, and ``plan:`` lines; the
driver entry still typechecks under its ``-i DRIVER``-only closure.
Pre-fix, the triad probe below does not build at all (its
``InTreeMstgPipeline`` import has no providing module for the
emission bridge); post-fix it is green.

Positive (+): valid shapes emit end to end through the real compiled
modules. All five legs emit the shared two-module sample with the
exact registry receipt (JVM/CLR/WasmGC/LLVM object formats and
emission capabilities); a three-module ``LibA -> LibB -> Main`` unit
emits with its exact roster, declaration count, and byte estimate;
emission agrees with the leg stage artifact and renders byte-exact
receipts; the 14-row ``driverEmitSelfCheck`` passes; the ordered
execution admits the correctly sorted ``LibA, LibB, Main`` roster
with its dependency edges; every leg serves in-process lowering.

Negative (-): malformed shapes fail closed and deterministically. A
hand-built ``-fno-code``-with-explicit-leg job refuses inside the
emission bridge with the canonical capability diagnostic (the edge
the plan fold never lets argv reach); serve plans refuse emission
(``lsp`` and seeded ``mcp`` spellings); empty units, duplicate
modules, and duplicate declarations across modules refuse with the
canonical leg diagnostics through the bridge; reversed, unknown,
self, and unknown-edge dependencies refuse with the diagnostic naming
the offender; the ordered execution refuses bad orderings; the
dispatch path contains no process delegation and no Python
interpreter dependency; the B6 identifiers appear only in
``InTreeMstgPipeline.hs``, never in the untouched siblings.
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

import Data.Either (isLeft)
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
  ( DriverEmission (..)
  , DriverExecution (..)
  , LegArtifact (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  , compileMstgPlan
  , describeDriverExecution
  , driverEmitSelfCheck
  , driverSelfCheck
  , executeDriverPlan
  , executeDriverPlanOrdered
  , executionOf
  , mstgLegSelfCheck
  , renderDriverEmission
  , renderLegArtifact
  , renderSelfCheck
  , verifyMstgForLeg
  , verifyMstgOrder
  )

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

sampleTwo :: [MstgInput]
sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]

sampleThree :: [MstgInput]
sampleThree =
  [MstgInput "LibA" ["f"], MstgInput "LibB" ["g", "h"], MstgInput "Main" ["main"]]

sortedDeps :: [(String, [String])]
sortedDeps = [("Main", ["LibB"]), ("LibB", ["LibA"])]

jvmArtifactTwo :: LegArtifact
jvmArtifactTwo =
  LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14

jvmReceiptTwo :: String
jvmReceiptTwo =
  "leg: -fjvm [jvm-bytecode] modules=2 decls=3 bytes=14 (JVM bytecode in .jar)"

jvmJob :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob defaultBackend ["--make", "Foo.hs"])

nocodeRefusal :: String
nocodeRefusal =
  "conflicting options: -fno-code requests no code generation, but "
    ++ "-fjvm selects the jvm emission leg; drop either flag"

main :: IO ()
main = do
  -- regression: the Phase-B3/B4/B5 contracts keep holding byte-for-byte
  -- under the new emission bridge.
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
  r11 <- check "leg-verify-preserved"
    (verifyMstgForLeg BackendJvm sampleTwo == Right jvmArtifactTwo)
  r12 <- check "leg-selfcheck-preserved"
    (length mstgLegSelfCheck == 8 && all sciPassed mstgLegSelfCheck)
  r13 <- check "compile-plan-preserved"
    (compileMstgPlan jvmJob sampleTwo == verifyMstgForLeg defaultBackend sampleTwo
      && isLeft (compileMstgPlan (PlanServeDaemon DaemonLsp) sampleTwo))
  -- positive: planned jobs emit checked receipts end to end.
  p01 <- check "emit-jvm-receipt"
    (executeDriverPlan jvmJob sampleTwo
      == Right (DriverEmission jvmArtifactTwo jvmReceiptTwo))
  p02 <- check "emit-clr-receipt"
    (executeDriverPlan (PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])) sampleTwo
      == Right (DriverEmission
          (LegArtifact BackendClr ["LibA", "Main"] 3 "CLR assembly (.dll)" "clr-assembly" 14)
          "leg: -fclr [clr-assembly] modules=2 decls=3 bytes=14 (CLR assembly (.dll))"))
  p03 <- check "emit-wasmgc-receipt"
    (executeDriverPlan (PlanCompileJob (CompilerJob BackendWasmGc ["-fwasmgc", "Foo.hs"])) sampleTwo
      == Right (DriverEmission
          (LegArtifact BackendWasmGc ["LibA", "Main"] 3 "WasmGC module (.wasm)" "wasm-module" 14)
          "leg: -fwasmgc [wasm-module] modules=2 decls=3 bytes=14 (WasmGC module (.wasm))"))
  p04 <- check "emit-llvm-receipt"
    (executeDriverPlan (PlanCompileJob (CompilerJob BackendLlvm ["-fllvm", "Foo.hs"])) sampleTwo
      == Right (DriverEmission
          (LegArtifact BackendLlvm ["LibA", "Main"] 3 "native object via LLVM (.o)" "native-object" 14)
          "leg: -fllvm [native-object] modules=2 decls=3 bytes=14 (native object via LLVM (.o))"))
  p05 <- check "emit-asm-receipt"
    (executeDriverPlan (PlanCompileJob (CompilerJob BackendAsm ["-fasm", "Foo.hs"])) sampleTwo
      == Right (DriverEmission
          (LegArtifact BackendAsm ["LibA", "Main"] 3 "native object via NCG (.o)" "native-object" 14)
          "leg: -fasm [native-object] modules=2 decls=3 bytes=14 (native object via NCG (.o))"))
  p06 <- check "emit-three-modules"
    (executeDriverPlan jvmJob sampleThree
      == Right (DriverEmission
          (LegArtifact BackendJvm ["LibA", "LibB", "Main"] 4 "JVM bytecode in .jar" "jvm-bytecode" 19)
          "leg: -fjvm [jvm-bytecode] modules=3 decls=4 bytes=19 (JVM bytecode in .jar)"))
  p07 <- check "emit-matches-leg-artifact"
    (fmap deArtifact (executeDriverPlan jvmJob sampleTwo)
      == compileMstgPlan jvmJob sampleTwo)
  p08 <- check "emit-receipt-renders"
    (fmap renderDriverEmission (executeDriverPlan jvmJob sampleTwo) == Right jvmReceiptTwo)
  p09 <- check "emit-selfcheck-all-ok" (all sciPassed driverEmitSelfCheck)
  p10 <- check "emit-selfcheck-row-count" (length driverEmitSelfCheck == 14)
  p11 <- check "emit-selfcheck-names"
    (map sciName driverEmitSelfCheck
      == ["emit-jvm-sample", "emit-clr-sample", "emit-matches-leg-artifact"
        , "emit-receipt-renders", "emit-serve-refuses"
        , "emit-nocode-capability-refuses", "emit-malformed-refuses"
        , "order-admits-sorted", "order-refuses-reversed"
        , "order-refuses-unknown", "order-refuses-self"
        , "ordered-emit-admits", "ordered-emit-refuses-order"
        , "ordered-emit-refuses-emission"])
  p12 <- check "emit-caps-admit-legs"
    (all (\backend -> supportsCapability backend CapInProcessLowering) allBackends
      && map (backendCapabilityName . emissionCapabilityOf) allBackends
        == ["native-object", "clr-assembly", "jvm-bytecode", "native-object", "wasm-module"])
  p13 <- check "order-admits-sorted"
    (verifyMstgOrder sampleThree sortedDeps == Right ["LibA", "LibB", "Main"])
  p14 <- check "order-roster-exact"
    (verifyMstgOrder sampleTwo [] == Right ["LibA", "Main"])
  p15 <- check "ordered-emit-admits"
    (executeDriverPlanOrdered jvmJob sampleThree sortedDeps
      == executeDriverPlan jvmJob sampleThree)
  p16 <- check "ordered-emit-matches-emission"
    (fmap deReceipt (executeDriverPlanOrdered jvmJob sampleTwo [])
      == fmap deReceipt (executeDriverPlan jvmJob sampleTwo))
  r14 <- check "render-leg-preserved" (renderLegArtifact jvmArtifactTwo == jvmReceiptTwo)
  p17 <- check "emit-selfcheck-render-ok"
    (renderSelfCheck [SelfCheckItem "emit-jvm-sample" True] == ["self-check: emit-jvm-sample ok"])
  -- negative: malformed shapes fail closed with the canonical text.
  n01 <- check "refuse-serve-plan" (executeDriverPlan (PlanServeDaemon DaemonLsp) sampleTwo == Left "mstg: plan serves lsp in-process; no compilation to verify")
  n02 <- check "refuse-serve-mcp-plan" (executeDriverPlan (PlanServeDaemon (DaemonMcp ["A.hs"])) sampleTwo == Left "mstg: plan serves mcp --seed A.hs in-process; no compilation to verify")
  n03 <- check "refuse-nocode-handbuilt" (executeDriverPlan (PlanCompileJob (CompilerJob BackendJvm ["-fno-code", "-fjvm", "Foo.hs"])) sampleTwo == Left nocodeRefusal)
  n04 <- check "refuse-nocode-plan-fold" (isLeft (planUnifiedDriver ["-fno-code", "-fjvm", "Foo.hs"]))
  n05 <- check "refuse-empty-inputs" (executeDriverPlan jvmJob [] == Left "mstg: no input modules")
  n06 <- check "refuse-dup-module" (executeDriverPlan jvmJob [MstgInput "LibA" ["f"], MstgInput "LibA" ["g"]] == Left "mstg: duplicate module LibA")
  n07 <- check "refuse-dup-decl-cross" (executeDriverPlan jvmJob [MstgInput "LibA" ["f"], MstgInput "Main" ["f"]] == Left "mstg: duplicate declaration f in modules LibA and Main")
  n08 <- check "refuse-order-reversed" (verifyMstgOrder [MstgInput "Main" ["main"], MstgInput "LibA" ["f"]] [("Main", ["LibA"])] == Left "mstg: module Main precedes its dependency LibA")
  n09 <- check "refuse-order-unknown" (verifyMstgOrder sampleTwo [("Main", ["LibZ"])] == Left "mstg: module Main imports unknown module LibZ")
  n10 <- check "refuse-order-self" (verifyMstgOrder sampleTwo [("Main", ["Main"])] == Left "mstg: module Main imports itself")
  n11 <- check "refuse-order-unknown-edge" (verifyMstgOrder sampleTwo [("LibZ", ["LibA"])] == Left "mstg: dependency edge for unknown module LibZ")
  n12 <- check "refuse-ordered-emit-bad-order" (isLeft (executeDriverPlanOrdered jvmJob sampleThree [("LibA", ["Main"])]))
  putStrLn jvmReceiptTwo
  let oks = [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10, r11, r12, r13, r14
            ,p01, p02, p03, p04, p05, p06, p07, p08, p09, p10, p11, p12, p13, p14, p15, p16, p17
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11, n12]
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
            "unified Phase-B6 probe build failed:\n"
            + build.stderr.decode("utf-8", "replace")[-4000:]
        )
    proc = _run([str(probe)], timeout=120)
    text = proc.stdout.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "unified Phase-B6 probe failed:\n" + text[-4000:]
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
            "unified Phase-B6 linkmeta build failed:\n" + build.stderr[-4000:]
        )
    _Built.linkmeta = binary
    return binary


FIXTURE = DRIVER / "fixtures-link-metadata" / "Main.link.json"

B6_IDENTIFIERS = (
    "DriverEmission", "executeDriverPlan", "renderDriverEmission",
    "verifyMstgOrder", "executeDriverPlanOrdered", "driverEmitSelfCheck",
)


class UnifiedW164DriverEmitTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w164-b6-"))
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
        self.assertEqual(int(m_assert.group(1)), 43)
        self.assertEqual(int(m_fail.group(1)), 0)
        self.assertEqual(int(m_skip.group(1)), 0)

    def test_regression_phase_b3_b4_b5_contracts_preserved(self) -> None:
        """The Phase-B3/B4/B5 plan/execution/leg folds keep their exact
        outcomes under the new emission bridge."""
        for name in ("plan-daemon-lsp-preserved",
                     "plan-job-default-preserved",
                     "plan-nocode-clr-refuses-preserved",
                     "render-serve-lsp-bytes",
                     "version-identity", "health-bytes",
                     "conflict-message-bytes",
                     "exec-describe-preserved",
                     "exec-fold-preserved",
                     "selfcheck-preserved",
                     "leg-verify-preserved",
                     "leg-selfcheck-preserved",
                     "compile-plan-preserved",
                     "render-leg-preserved"):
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
    def test_positive_emission_receipts(self) -> None:
        for name in ("emit-jvm-receipt", "emit-clr-receipt",
                     "emit-wasmgc-receipt", "emit-llvm-receipt",
                     "emit-asm-receipt", "emit-three-modules",
                     "emit-matches-leg-artifact", "emit-receipt-renders"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_emission_rendering(self) -> None:
        for name in ("emit-selfcheck-all-ok",
                     "emit-selfcheck-row-count", "emit-selfcheck-names",
                     "emit-selfcheck-render-ok", "emit-caps-admit-legs",
                     "order-admits-sorted", "order-roster-exact",
                     "ordered-emit-admits",
                     "ordered-emit-matches-emission"):
            self.assertIn(f"[PASS] {name}", self.output)
        self.assertIn(
            "leg: -fjvm [jvm-bytecode] modules=2 decls=3 bytes=14 "
            "(JVM bytecode in .jar)",
            self.output)

    def test_positive_note_defined_once(self) -> None:
        """All three driver Notes live exactly once in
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
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified driver checked emission\]",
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
            self.assertNotRegex(
                src, r"^-- Note \[Unified driver checked emission\]",
                f"{path.name} redefines the emission Note")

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
    def test_negative_emission_refuses_closed(self) -> None:
        for name in ("refuse-serve-plan", "refuse-serve-mcp-plan",
                     "refuse-nocode-handbuilt", "refuse-nocode-plan-fold",
                     "refuse-empty-inputs", "refuse-dup-module",
                     "refuse-dup-decl-cross",
                     "refuse-order-reversed", "refuse-order-unknown",
                     "refuse-order-self", "refuse-order-unknown-edge",
                     "refuse-ordered-emit-bad-order"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_negative_no_spawn_in_dispatch_path(self) -> None:
        """The emission bridge is structural: no process delegation or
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
        """The B6 bridge identifiers live only in
        ``InTreeMstgPipeline.hs``: the untouched siblings keep their
        Phase-B3/B4/B5 contracts byte-identical."""
        for path in (DRIVER / "UnifiedBackend.hs",
                     DRIVER / "UnifiedCli.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            for token in B6_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{path.name} carries B6 identifier {token}")


if __name__ == "__main__":
    unittest.main()
