# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B8 (unified:driver-assembly).

The Phase-B7 driver linked ordered emissions to deterministic target
packages, but the pipeline stopped there: no driver-owned fold
assembled a linked package into a checked executable/archive receipt,
no fold verified a multi-target cross-backend batch for ``--target``
consistency across every ``GHC.Driver.Backend`` leg (two entries
selecting the same leg linked silently side by side), and every
refusal travelled as a bare ``String`` with no structured GHC-style
diagnostic (stage, severity, message). The fix lands the
driver-owned Phase-B8 target assembly bridge without touching
``native-hs/ghcd/``, ``native-hs/codegen/``, or
``native-hs/native-cli/``: ``native-hs/driver/InTreeMstgPipeline.hs``
gains ``DriverDiag`` / ``DiagSeverity`` / ``renderDriverDiag``
(GHC-style ``<stage>: <severity>: <message>`` rendering over
byte-identical legacy messages) / ``linkWithDiag`` (linking wired to
structured diagnostics with per-stage tagging) / ``TargetEntry`` /
``verifyTargetBatch`` (empty, duplicate-leg, and per-entry
fail-closed batch verification) / ``renderTargetBatch`` /
``ExeReceipt`` / ``assembleDriverPackage`` / ``renderExeReceipt``
plus the ``driverAssembleSelfCheck`` receipt, all documented by the
new ``Note [Unified driver target assembly]``.
``native-hs/driver/Main.hs`` stays byte-identical: the committed
Phase-B3/B4 lane gates keep building it under its ``-i DRIVER``-only
closure with ``-Wall -Werror``. Selection, verification, ordering,
linking, assembly, batching, rendering, and self-check rows stay pure
and total and delegate to no external process (INV-COMP-006); one
registry serves every surface (INV-COMP-007).

Regression: the exact pre-fix contracts keep holding. The plan,
route, execution, render, leg-verification, emission, ordering, and
linking folds keep their outcomes byte-for-byte (the 10-row
``driverSelfCheck``, the 8-row ``mstgLegSelfCheck``, the 14-row
``driverEmitSelfCheck``, and the 14-row ``driverLinkSelfCheck``
keep their names and passes); the ordered emission and linked
package receipts keep their bytes; the linkmeta ``decode``/
``roundtrip`` lanes stay byte-identical and the refusal path keeps
its exact usage, ``backend:``, and ``plan:`` lines; the driver entry
still typechecks under its ``-i DRIVER``-only closure. Pre-fix, the
triad probe below does not build at all (its ``InTreeMstgPipeline``
import has no providing module for the assembly bridge); post-fix it
is green.

Positive (+): valid shapes assemble end to end through the real
compiled modules. Structured diagnostics render GHC-style for both
severities and wrap successful links; every refusal stage tags
correctly (``mstg``/``link``/``plan``); all five legs link in one
batch with the exact registry batch line; single-entry batches link;
the 17-row ``driverAssembleSelfCheck`` passes; all five legs
assemble to their exact executable/archive receipts; assembling
preserves the verified link; every leg serves in-process lowering.

Negative (-): malformed shapes fail closed and deterministically. An
empty batch refuses; two entries selecting the same leg refuse
naming the duplicated flag (``-fjvm`` and ``-fclr`` shapes); serve
plans refuse inside batches with the canonical leg diagnostic and
the first refusal wins; structured diagnostics preserve the legacy
bytes exactly; malformed units refuse through the diagnostic bridge
with the right stage (empty inputs, duplicate modules, shadowing
boot modules, unknown and self imports, reversed orderings,
``-fno-code`` capability violations); a caller roster that does not
match the emission roster refuses; duplicate and empty boot rosters
refuse; the dispatch path contains no process delegation and no
Python interpreter dependency; the B8 identifiers appear only in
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
  , describeBackendTarget
  , btObjectFormat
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
  ( DiagSeverity (..)
  , DriverDiag (..)
  , DriverEmission (..)
  , DriverExecution (..)
  , ExeReceipt (..)
  , LegArtifact (..)
  , LinkReceipt (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  , TargetEntry (..)
  , assembleDriverPackage
  , compileMstgPlan
  , describeDriverExecution
  , driverAssembleSelfCheck
  , driverEmitSelfCheck
  , driverLinkSelfCheck
  , driverSelfCheck
  , executeDriverPlan
  , executeDriverPlanOrdered
  , executionOf
  , linkDriverEmission
  , linkDriverPlanOrdered
  , linkWithDiag
  , mstgLegSelfCheck
  , renderDriverDiag
  , renderDriverEmission
  , renderExeReceipt
  , renderLegArtifact
  , renderLinkReceipt
  , renderTargetBatch
  , verifyLinkManifest
  , verifyMstgForLeg
  , verifyTargetBatch
  )

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

sampleTwo :: [MstgInput]
sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]

sampleBoot :: [String]
sampleBoot = ["Prelude"]

jvmArtifactTwo :: LegArtifact
jvmArtifactTwo =
  LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14

jvmEmissionTwo :: DriverEmission
jvmEmissionTwo =
  DriverEmission jvmArtifactTwo (renderLegArtifact jvmArtifactTwo)

jvmReceiptTwo :: String
jvmReceiptTwo =
  "leg: -fjvm [jvm-bytecode] modules=2 decls=3 bytes=14 (JVM bytecode in .jar)"

jvmLinkReceipt :: String
jvmLinkReceipt =
  "link: -fjvm [jvm-bytecode] package=target-jvm-2m1b.jar home=2 boot=1 (JVM bytecode in .jar)"

jvmExeReceipt :: String
jvmExeReceipt =
  "exe: -fjvm [jvm-bytecode] executable=exe-target-jvm-2m1b.jar from=target-jvm-2m1b.jar home=2 boot=1 (JVM bytecode in .jar)"

fiveBatchReceipt :: String
fiveBatchReceipt =
  "target: batch legs=5 packages=target-jvm-2m1b.jar,target-clr-2m1b.dll,target-wasmgc-2m1b.wasm,target-llvm-2m1b.o,target-asm-2m1b.o"

jvmJob :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob defaultBackend ["--make", "Foo.hs"])

clrJob :: UnifiedDriverPlan
clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])

wasmgcJob :: UnifiedDriverPlan
wasmgcJob = PlanCompileJob (CompilerJob BackendWasmGc ["-fwasmgc", "Foo.hs"])

llvmJob :: UnifiedDriverPlan
llvmJob = PlanCompileJob (CompilerJob BackendLlvm ["-fllvm", "Foo.hs"])

asmJob :: UnifiedDriverPlan
asmJob = PlanCompileJob (CompilerJob BackendAsm ["-fasm", "Foo.hs"])

serveJob :: UnifiedDriverPlan
serveJob = PlanServeDaemon DaemonLsp

jvmEntry :: TargetEntry
jvmEntry = TargetEntry jvmJob sampleTwo [] sampleBoot

fiveEntries :: [TargetEntry]
fiveEntries =
  [ TargetEntry jvmJob sampleTwo [] sampleBoot
  , TargetEntry clrJob sampleTwo [] sampleBoot
  , TargetEntry wasmgcJob sampleTwo [] sampleBoot
  , TargetEntry llvmJob sampleTwo [] sampleBoot
  , TargetEntry asmJob sampleTwo [] sampleBoot
  ]

jvmLinkTwo :: LinkReceipt
jvmLinkTwo = case linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot of
  Right receipt -> receipt
  Left err -> error err

nocodeRefusal :: String
nocodeRefusal =
  "conflicting options: -fno-code requests no code generation, but "
    ++ "-fjvm selects the jvm emission leg; drop either flag"

serveRefusal :: String
serveRefusal = "mstg: plan serves lsp in-process; no compilation to verify"

exeFor :: UnifiedDriverPlan -> String
exeFor plan = case linkDriverPlanOrdered plan sampleTwo [] sampleBoot of
  Right receipt -> renderExeReceipt (assembleDriverPackage receipt)
  Left err -> error err

diagStageOf :: Either DriverDiag LinkReceipt -> String
diagStageOf result = case result of
  Left diag -> ddStage diag
  Right _ -> "<linked>"

diagMessageOf :: Either DriverDiag LinkReceipt -> String
diagMessageOf result = case result of
  Left diag -> ddMessage diag
  Right _ -> "<linked>"

renderDiagOf :: Either DriverDiag LinkReceipt -> String
renderDiagOf result = case result of
  Left diag -> renderDriverDiag diag
  Right _ -> "<linked>"

main :: IO ()
main = do
  -- regression: the Phase-B3/B4/B5/B6/B7 contracts keep holding byte-for-byte
  -- under the new assembly bridge.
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
  r14 <- check "render-leg-preserved" (renderLegArtifact jvmArtifactTwo == jvmReceiptTwo)
  r15 <- check "emit-preserved"
    (executeDriverPlan jvmJob sampleTwo == Right jvmEmissionTwo
      && fmap renderDriverEmission (executeDriverPlan jvmJob sampleTwo) == Right jvmReceiptTwo)
  r16 <- check "emit-selfcheck-preserved"
    (length driverEmitSelfCheck == 14 && all sciPassed driverEmitSelfCheck)
  r17 <- check "ordered-emit-preserved"
    (executeDriverPlanOrdered jvmJob sampleTwo [("Main", ["LibA"])]
      == executeDriverPlan jvmJob sampleTwo)
  r18 <- check "link-preserved"
    (fmap renderLinkReceipt (linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot)
      == Right jvmLinkReceipt)
  r19 <- check "link-selfcheck-preserved"
    (length driverLinkSelfCheck == 14 && all sciPassed driverLinkSelfCheck)
  r20 <- check "link-package-preserved"
    (fmap lrPackage (linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot)
      == Right "target-jvm-2m1b.jar")
  r21 <- check "link-boot-import-preserved"
    (verifyLinkManifest sampleTwo [("Main", ["Prelude"])] sampleBoot == Right ["LibA", "Main"])
  -- positive: planned jobs assemble end to end with structured diagnostics.
  p01 <- check "diag-renders-error"
    (renderDriverDiag (DriverDiag "link" DiagError "link: module Main imports itself")
      == "link: error: link: module Main imports itself")
  p02 <- check "diag-renders-warning"
    (renderDriverDiag (DriverDiag "plan" DiagWarning "slow leg")
      == "plan: warning: slow leg")
  p03 <- check "diag-wraps-success"
    (linkWithDiag jvmJob sampleTwo [] sampleBoot == Right jvmLinkTwo)
  p04 <- check "diag-tags-stages"
    (linkWithDiag jvmJob [] [] sampleBoot
      == Left (DriverDiag "mstg" DiagError "mstg: no input modules")
      && linkWithDiag jvmJob [MstgInput "Prelude" ["f"]] [] sampleBoot
        == Left (DriverDiag "link" DiagError "link: module Prelude shadows boot module Prelude")
      && linkWithDiag jvmJob sampleTwo [("Main", ["Main"])] sampleBoot
        == Left (DriverDiag "mstg" DiagError "mstg: module Main imports itself")
      && linkWithDiag
          (PlanCompileJob (CompilerJob BackendJvm ["-fno-code", "-fjvm", "Foo.hs"]))
          sampleTwo [] sampleBoot
        == Left (DriverDiag "plan" DiagError nocodeRefusal))
  p05 <- check "batch-links-five-legs"
    (fmap length (verifyTargetBatch fiveEntries) == Right 5)
  p06 <- check "batch-renders-five"
    (fmap renderTargetBatch (verifyTargetBatch fiveEntries) == Right fiveBatchReceipt)
  p07 <- check "batch-renders-two"
    (fmap renderTargetBatch (verifyTargetBatch [jvmEntry, TargetEntry clrJob sampleTwo [] sampleBoot])
      == Right "target: batch legs=2 packages=target-jvm-2m1b.jar,target-clr-2m1b.dll")
  p08 <- check "batch-single"
    (verifyTargetBatch [jvmEntry] == Right [jvmLinkTwo])
  p09 <- check "assemble-selfcheck-all-ok" (all sciPassed driverAssembleSelfCheck)
  p10 <- check "assemble-selfcheck-row-count" (length driverAssembleSelfCheck == 17)
  p11 <- check "assemble-selfcheck-names"
    (map sciName driverAssembleSelfCheck
      == ["diag-renders-error", "diag-renders-warning", "diag-link-wraps-success"
        , "diag-tags-mstg-stage", "diag-tags-link-stage", "diag-tags-plan-stage"
        , "target-batch-links-legs", "target-batch-renders", "target-batch-single"
        , "target-batch-empty-refuses", "target-batch-duplicate-refuses"
        , "target-batch-serve-refuses", "target-batch-first-refusal-wins"
        , "exe-assembles-jvm", "exe-receipt-renders", "exe-preserves-link"
        , "exe-renders-clr"])
  p12 <- check "exe-receipts-all-legs"
    (exeFor jvmJob == jvmExeReceipt
      && exeFor clrJob == "exe: -fclr [clr-assembly] executable=exe-target-clr-2m1b.dll from=target-clr-2m1b.dll home=2 boot=1 (CLR assembly (.dll))"
      && exeFor wasmgcJob == "exe: -fwasmgc [wasm-module] executable=exe-target-wasmgc-2m1b.wasm from=target-wasmgc-2m1b.wasm home=2 boot=1 (WasmGC module (.wasm))"
      && exeFor llvmJob == "exe: -fllvm [native-object] executable=exe-target-llvm-2m1b.o from=target-llvm-2m1b.o home=2 boot=1 (native object via LLVM (.o))"
      && exeFor asmJob == "exe: -fasm [native-object] executable=exe-target-asm-2m1b.o from=target-asm-2m1b.o home=2 boot=1 (native object via NCG (.o))")
  p13 <- check "exe-preserves-link"
    (erLink (assembleDriverPackage jvmLinkTwo) == jvmLinkTwo
      && erExecutable (assembleDriverPackage jvmLinkTwo) == "exe-target-jvm-2m1b.jar"
      && assembleDriverPackage jvmLinkTwo
        == ExeReceipt jvmLinkTwo "exe-target-jvm-2m1b.jar" jvmExeReceipt)
  p14 <- check "caps-admit-legs"
    (all (\backend -> supportsCapability backend CapInProcessLowering) allBackends
      && map (backendCapabilityName . emissionCapabilityOf) allBackends
        == ["native-object", "clr-assembly", "jvm-bytecode", "native-object", "wasm-module"]
      && map (btObjectFormat . describeBackendTarget) allBackends
        == ["native object via NCG (.o)", "CLR assembly (.dll)"
          , "JVM bytecode in .jar", "native object via LLVM (.o)"
          , "WasmGC module (.wasm)"])
  -- negative: malformed shapes fail closed with the canonical text.
  n01 <- check "refuse-empty-batch" (verifyTargetBatch [] == Left "target: no target legs")
  n02 <- check "refuse-duplicate-leg"
    (verifyTargetBatch [jvmEntry, jvmEntry] == Left "target: duplicate leg -fjvm")
  n03 <- check "refuse-duplicate-leg-clr"
    (verifyTargetBatch [TargetEntry clrJob sampleTwo [] sampleBoot
      , TargetEntry clrJob sampleTwo [] sampleBoot]
      == Left "target: duplicate leg -fclr")
  n04 <- check "refuse-serve-in-batch"
    (verifyTargetBatch [TargetEntry serveJob sampleTwo [] sampleBoot] == Left serveRefusal)
  n05 <- check "refuse-first-refusal-wins"
    (verifyTargetBatch [TargetEntry serveJob sampleTwo [] sampleBoot, jvmEntry]
      == Left serveRefusal
      && verifyTargetBatch [jvmEntry, TargetEntry serveJob sampleTwo [] sampleBoot]
        == Left serveRefusal)
  n06 <- check "refuse-diag-preserves-bytes"
    (diagMessageOf (linkWithDiag jvmJob [] [] sampleBoot)
      == "mstg: no input modules"
      && renderDiagOf (linkWithDiag jvmJob [] [] sampleBoot)
        == "mstg: error: mstg: no input modules"
      && renderDiagOf
          (linkWithDiag jvmJob sampleTwo [("Main", ["Main"])] sampleBoot)
        == "mstg: error: mstg: module Main imports itself")
  n07 <- check "refuse-diag-mstg-shapes"
    (linkWithDiag jvmJob [MstgInput "LibA" ["f"], MstgInput "LibA" ["g"]] [] sampleBoot
      == Left (DriverDiag "mstg" DiagError "mstg: duplicate module LibA")
      && diagStageOf (linkWithDiag jvmJob [] [] sampleBoot) == "mstg")
  n08 <- check "refuse-diag-link-shapes"
    (linkWithDiag (PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"]))
        [MstgInput "Prelude" ["f"]] [] sampleBoot
      == Left (DriverDiag "link" DiagError "link: module Prelude shadows boot module Prelude")
      && verifyLinkManifest sampleTwo [("Main", ["LibZ"])] sampleBoot
        == Left "link: module Main imports unknown module LibZ"
      && linkWithDiag jvmJob sampleTwo [("Main", ["LibZ"])] sampleBoot
        == Left (DriverDiag "mstg" DiagError "mstg: module Main imports unknown module LibZ"))
  n09 <- check "refuse-diag-order-shape"
    (verifyLinkManifest sampleTwo [("LibA", ["Main"])] sampleBoot
      == Left "link: module LibA precedes its dependency Main"
      && linkWithDiag jvmJob sampleTwo [("LibA", ["Main"])] sampleBoot
        == Left (DriverDiag "mstg" DiagError "mstg: module LibA precedes its dependency Main"))
  n10 <- check "refuse-diag-plan-shape"
    (linkWithDiag
        (PlanCompileJob (CompilerJob BackendJvm ["-fno-code", "-fjvm", "Foo.hs"]))
        sampleTwo [] sampleBoot
      == Left (DriverDiag "plan" DiagError nocodeRefusal)
      && isLeft (planUnifiedDriver ["-fno-code", "-fjvm", "Foo.hs"]))
  n11 <- check "refuse-roster-mismatch"
    (linkDriverEmission jvmEmissionTwo ["LibA"] sampleBoot
      == Left "link: roster does not match emission: [\"LibA\"]")
  n12 <- check "refuse-dup-boot-batch"
    (verifyTargetBatch [TargetEntry jvmJob sampleTwo [] ["Prelude", "Prelude"]]
      == Left "link: duplicate boot module Prelude")
  n13 <- check "refuse-empty-boot-batch"
    (verifyTargetBatch [TargetEntry jvmJob sampleTwo [] [""]]
      == Left "link: boot module with empty name")
  n14 <- check "refuse-malformed-second-entry"
    (verifyTargetBatch [jvmEntry, TargetEntry clrJob [] [] sampleBoot]
      == Left "mstg: no input modules")
  putStrLn jvmExeReceipt
  putStrLn fiveBatchReceipt
  let oks = [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10, r11, r12, r13, r14, r15, r16, r17, r18, r19, r20, r21
            ,p01, p02, p03, p04, p05, p06, p07, p08, p09, p10, p11, p12, p13, p14
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11, n12, n13, n14]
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
            "unified Phase-B8 probe build failed:\n"
            + build.stderr.decode("utf-8", "replace")[-4000:]
        )
    proc = _run([str(probe)], timeout=120)
    text = proc.stdout.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "unified Phase-B8 probe failed:\n" + text[-4000:]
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
            "unified Phase-B8 linkmeta build failed:\n" + build.stderr[-4000:]
        )
    _Built.linkmeta = binary
    return binary


FIXTURE = DRIVER / "fixtures-link-metadata" / "Main.link.json"

B8_IDENTIFIERS = (
    "DiagSeverity", "DriverDiag", "renderDriverDiag",
    "asDriverDiag", "linkWithDiag", "TargetEntry",
    "verifyTargetBatch", "renderTargetBatch", "ExeReceipt",
    "assembleDriverPackage", "renderExeReceipt",
    "driverAssembleSelfCheck",
)


class UnifiedW167DriverB8TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w167-b8-"))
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
        self.assertEqual(int(m_assert.group(1)), 49)
        self.assertEqual(int(m_fail.group(1)), 0)
        self.assertEqual(int(m_skip.group(1)), 0)

    def test_regression_phase_b3_b4_b5_b6_b7_contracts_preserved(self) -> None:
        """The Phase-B3/B4/B5/B6/B7 plan/execution/leg/emission/link
        folds keep their exact outcomes under the new assembly
        bridge."""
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
                     "render-leg-preserved",
                     "emit-preserved",
                     "emit-selfcheck-preserved",
                     "ordered-emit-preserved",
                     "link-preserved",
                     "link-selfcheck-preserved",
                     "link-package-preserved",
                     "link-boot-import-preserved"):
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
    def test_positive_assembly_receipts(self) -> None:
        for name in ("diag-renders-error", "diag-renders-warning",
                     "diag-wraps-success", "diag-tags-stages",
                     "batch-links-five-legs", "batch-renders-five",
                     "batch-renders-two", "batch-single",
                     "exe-receipts-all-legs", "exe-preserves-link"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_assembly_rendering(self) -> None:
        for name in ("assemble-selfcheck-all-ok",
                     "assemble-selfcheck-row-count",
                     "assemble-selfcheck-names",
                     "caps-admit-legs"):
            self.assertIn(f"[PASS] {name}", self.output)
        self.assertIn(
            "exe: -fjvm [jvm-bytecode] executable=exe-target-jvm-2m1b.jar "
            "from=target-jvm-2m1b.jar home=2 boot=1 (JVM bytecode in .jar)",
            self.output)
        self.assertIn(
            "target: batch legs=5 packages=target-jvm-2m1b.jar,"
            "target-clr-2m1b.dll,target-wasmgc-2m1b.wasm,"
            "target-llvm-2m1b.o,target-asm-2m1b.o",
            self.output)

    def test_positive_note_defined_once(self) -> None:
        """All five driver Notes live exactly once in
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
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified driver target linking\]",
                           exec_src, re.M)), 1)
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified driver target assembly\]",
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
            self.assertNotRegex(
                src, r"^-- Note \[Unified driver target linking\]",
                f"{path.name} redefines the linking Note")
            self.assertNotRegex(
                src, r"^-- Note \[Unified driver target assembly\]",
                f"{path.name} redefines the assembly Note")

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
    def test_negative_assembly_refuses_closed(self) -> None:
        for name in ("refuse-empty-batch", "refuse-duplicate-leg",
                     "refuse-duplicate-leg-clr", "refuse-serve-in-batch",
                     "refuse-first-refusal-wins",
                     "refuse-diag-preserves-bytes",
                     "refuse-diag-mstg-shapes", "refuse-diag-link-shapes",
                     "refuse-diag-order-shape", "refuse-diag-plan-shape",
                     "refuse-roster-mismatch", "refuse-dup-boot-batch",
                     "refuse-empty-boot-batch",
                     "refuse-malformed-second-entry"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_negative_no_spawn_in_dispatch_path(self) -> None:
        """The assembly bridge is structural: no process delegation or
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
        """The B8 bridge identifiers live only in
        ``InTreeMstgPipeline.hs``: the untouched siblings keep their
        Phase-B3/B4/B5/B6/B7 contracts byte-identical."""
        for path in (DRIVER / "UnifiedBackend.hs",
                     DRIVER / "UnifiedCli.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            for token in B8_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{path.name} carries B8 identifier {token}")


if __name__ == "__main__":
    unittest.main()

