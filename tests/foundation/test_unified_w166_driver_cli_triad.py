# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B7 (unified:driver-cli-link).

The Phase-B6 driver bridged planned compile jobs to checked emission
receipts with dependency ordering, but nothing linked an ordered
emission to a deterministic target package: no driver-owned fold
checked the multi-module dependency manifest against a boot-archive
roster (imports of already-linked units such as the Prelude had no
in-process resolution, and a home module shadowing a boot module had
no fail-closed diagnostic), and no receipt type carried the linked
target package (file name, home/boot counts, object format) beside
its deterministic render line. The fix lands the driver-owned
Phase-B7 target linking bridge without touching
``native-hs/ghcd/``, ``native-hs/codegen/``, or
``native-hs/native-cli/``: ``native-hs/driver/InTreeMstgPipeline.hs``
gains ``LinkReceipt`` / ``verifyLinkManifest`` (manifest checked
against the home roster plus the boot-archive roster) /
``linkDriverEmission`` (verified emission bound to its deterministic
package receipt) / ``renderLinkReceipt`` /
``linkDriverPlanOrdered`` (emission wired to ordering wired to
linking) plus the ``driverLinkSelfCheck`` receipt, all documented by
the new ``Note [Unified driver target linking]``.
``native-hs/driver/Main.hs`` stays byte-identical: the committed
Phase-B3/B4 lane gates keep building it under its ``-i DRIVER``-only
closure with ``-Wall -Werror``. Selection, verification, ordering,
linking, rendering, and self-check rows stay pure and total and
delegate to no external process (INV-COMP-006); one registry serves
every surface (INV-COMP-007).

Regression: the exact pre-fix contracts keep holding. The plan,
route, execution, render, leg-verification, and emission folds keep
their outcomes byte-for-byte (the 10-row ``driverSelfCheck``, the
8-row ``mstgLegSelfCheck``, and the 14-row ``driverEmitSelfCheck``
keep their names and passes); the ordered emission bridge keeps its
receipts; the linkmeta ``decode``/``roundtrip`` lanes stay
byte-identical and the refusal path keeps its exact usage,
``backend:``, and ``plan:`` lines; the driver entry still typechecks
under its ``-i DRIVER``-only closure. Pre-fix, the triad probe below
does not build at all (its ``InTreeMstgPipeline`` import has no
providing module for the linking bridge); post-fix it is green.

Positive (+): valid shapes link end to end through the real compiled
modules. All five legs link the shared two-module sample with the
exact registry receipt (JVM/CLR/WasmGC/LLVM package names, emission
capabilities, and object formats); a three-module
``LibA -> LibB -> Main`` unit links against the ``Prelude``
boot-archive roster with its exact package name, roster, and counts;
boot imports resolve; linking agrees with the emission stage roster;
the 14-row ``driverLinkSelfCheck`` passes; the ordered three-module
link admits the correctly sorted roster; every leg serves
in-process lowering.

Negative (-): malformed shapes fail closed and deterministically. A
hand-built ``-fno-code``-with-explicit-leg job refuses inside the
linking bridge with the canonical capability diagnostic; serve plans
refuse linking (``lsp`` and seeded ``mcp`` spellings); empty units,
duplicate modules, and home modules shadowing boot modules refuse
with the canonical diagnostics; unknown, self, and unknown-edge
imports refuse with the diagnostic naming the offender; reversed
orderings refuse; a caller roster that does not match the emission
roster refuses; duplicate and empty boot rosters refuse; the
dispatch path contains no process delegation and no Python
interpreter dependency; the B7 identifiers appear only in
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
  ( DriverEmission (..)
  , DriverExecution (..)
  , LegArtifact (..)
  , LinkReceipt (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  , compileMstgPlan
  , describeDriverExecution
  , driverEmitSelfCheck
  , driverLinkSelfCheck
  , driverSelfCheck
  , executeDriverPlan
  , executeDriverPlanOrdered
  , executionOf
  , linkDriverEmission
  , linkDriverPlanOrdered
  , mstgLegSelfCheck
  , renderDriverEmission
  , renderLegArtifact
  , renderLinkReceipt
  , verifyLinkManifest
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

sortedDeps :: [(String, [String])]
sortedDeps = [("Main", ["LibB"]), ("LibB", ["LibA"])]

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

jvmLinkThreeReceipt :: String
jvmLinkThreeReceipt =
  "link: -fjvm [jvm-bytecode] package=target-jvm-3m1b.jar home=3 boot=1 (JVM bytecode in .jar)"

jvmJob :: UnifiedDriverPlan
jvmJob = PlanCompileJob (CompilerJob defaultBackend ["--make", "Foo.hs"])

jvmThreeJob :: UnifiedDriverPlan
jvmThreeJob = PlanCompileJob (CompilerJob defaultBackend ["--make", "Foo.hs", "Bar.hs"])

nocodeRefusal :: String
nocodeRefusal =
  "conflicting options: -fno-code requests no code generation, but "
    ++ "-fjvm selects the jvm emission leg; drop either flag"

main :: IO ()
main = do
  -- regression: the Phase-B3/B4/B5/B6 contracts keep holding byte-for-byte
  -- under the new linking bridge.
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
    (executeDriverPlanOrdered jvmThreeJob sampleThree sortedDeps
      == executeDriverPlan jvmThreeJob sampleThree)
  -- positive: planned jobs link to deterministic target packages end to end.
  p01 <- check "link-jvm-receipt"
    (fmap renderLinkReceipt (linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot)
      == Right jvmLinkReceipt)
  p02 <- check "link-clr-receipt"
    (fmap renderLinkReceipt
      (linkDriverPlanOrdered
        (PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])) sampleTwo [] sampleBoot)
      == Right "link: -fclr [clr-assembly] package=target-clr-2m1b.dll home=2 boot=1 (CLR assembly (.dll))")
  p03 <- check "link-wasmgc-receipt"
    (fmap renderLinkReceipt
      (linkDriverPlanOrdered
        (PlanCompileJob (CompilerJob BackendWasmGc ["-fwasmgc", "Foo.hs"])) sampleTwo [] sampleBoot)
      == Right "link: -fwasmgc [wasm-module] package=target-wasmgc-2m1b.wasm home=2 boot=1 (WasmGC module (.wasm))")
  p04 <- check "link-llvm-receipt"
    (fmap renderLinkReceipt
      (linkDriverPlanOrdered
        (PlanCompileJob (CompilerJob BackendLlvm ["-fllvm", "Foo.hs"])) sampleTwo [] sampleBoot)
      == Right "link: -fllvm [native-object] package=target-llvm-2m1b.o home=2 boot=1 (native object via LLVM (.o))")
  p05 <- check "link-asm-receipt"
    (fmap renderLinkReceipt
      (linkDriverPlanOrdered
        (PlanCompileJob (CompilerJob BackendAsm ["-fasm", "Foo.hs"])) sampleTwo [] sampleBoot)
      == Right "link: -fasm [native-object] package=target-asm-2m1b.o home=2 boot=1 (native object via NCG (.o))")
  p06 <- check "link-three-modules"
    (fmap renderLinkReceipt (linkDriverPlanOrdered jvmThreeJob sampleThree sortedDeps sampleBoot)
      == Right jvmLinkThreeReceipt)
  p07 <- check "link-receipt-renders"
    (fmap lrPackage (linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot)
      == Right "target-jvm-2m1b.jar"
      && fmap renderLinkReceipt (linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot)
        == Right jvmLinkReceipt)
  p08 <- check "link-selfcheck-all-ok" (all sciPassed driverLinkSelfCheck)
  p09 <- check "link-selfcheck-row-count" (length driverLinkSelfCheck == 14)
  p10 <- check "link-selfcheck-names"
    (map sciName driverLinkSelfCheck
      == ["link-jvm-sample", "link-clr-sample", "link-package-names"
        , "link-receipt-renders", "link-boot-import-admits"
        , "link-order-admits-sorted", "link-roster-matches-emission"
        , "link-serve-refuses", "link-nocode-capability-refuses"
        , "link-malformed-refuses", "link-shadow-refuses"
        , "link-unknown-import-refuses", "link-self-import-refuses"
        , "link-bad-order-refuses"])
  p11 <- check "link-matches-emission-roster"
    (fmap (laModules . deArtifact . lrEmission)
      (linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot) == Right ["LibA", "Main"])
  p12 <- check "link-boot-import-admits"
    (verifyLinkManifest sampleTwo [("Main", ["Prelude"])] sampleBoot == Right ["LibA", "Main"])
  p13 <- check "link-order-admits-sorted"
    (verifyLinkManifest sampleThree sortedDeps sampleBoot == Right ["LibA", "LibB", "Main"])
  p14 <- check "link-caps-admit-legs"
    (all (\backend -> supportsCapability backend CapInProcessLowering) allBackends
      && map (backendCapabilityName . emissionCapabilityOf) allBackends
        == ["native-object", "clr-assembly", "jvm-bytecode", "native-object", "wasm-module"]
      && map (btObjectFormat . describeBackendTarget) allBackends
        == ["native object via NCG (.o)", "CLR assembly (.dll)"
          , "JVM bytecode in .jar", "native object via LLVM (.o)"
          , "WasmGC module (.wasm)"])
  -- negative: malformed shapes fail closed with the canonical text.
  n01 <- check "refuse-serve-plan" (linkDriverPlanOrdered (PlanServeDaemon DaemonLsp) sampleTwo [] sampleBoot == Left "mstg: plan serves lsp in-process; no compilation to verify")
  n02 <- check "refuse-serve-mcp-plan" (linkDriverPlanOrdered (PlanServeDaemon (DaemonMcp ["A.hs"])) sampleTwo [] sampleBoot == Left "mstg: plan serves mcp --seed A.hs in-process; no compilation to verify")
  n03 <- check "refuse-nocode-handbuilt" (linkDriverPlanOrdered (PlanCompileJob (CompilerJob BackendJvm ["-fno-code", "-fjvm", "Foo.hs"])) sampleTwo [] sampleBoot == Left nocodeRefusal)
  n04 <- check "refuse-nocode-plan-fold" (isLeft (planUnifiedDriver ["-fno-code", "-fjvm", "Foo.hs"]))
  n05 <- check "refuse-empty-inputs" (linkDriverPlanOrdered jvmJob [] [] sampleBoot == Left "mstg: no input modules")
  n06 <- check "refuse-dup-module" (linkDriverPlanOrdered jvmJob [MstgInput "LibA" ["f"], MstgInput "LibA" ["g"]] [] sampleBoot == Left "mstg: duplicate module LibA")
  n07 <- check "refuse-shadow-boot" (verifyLinkManifest [MstgInput "Prelude" ["f"]] [] sampleBoot == Left "link: module Prelude shadows boot module Prelude")
  n08 <- check "refuse-unknown-import" (verifyLinkManifest sampleTwo [("Main", ["LibZ"])] sampleBoot == Left "link: module Main imports unknown module LibZ")
  n09 <- check "refuse-self-import" (verifyLinkManifest sampleTwo [("Main", ["Main"])] sampleBoot == Left "link: module Main imports itself")
  n10 <- check "refuse-unknown-edge" (verifyLinkManifest sampleTwo [("LibZ", ["LibA"])] sampleBoot == Left "link: dependency edge for unknown module LibZ")
  n11 <- check "refuse-bad-order" (isLeft (linkDriverPlanOrdered jvmThreeJob sampleThree [("LibA", ["Main"])] sampleBoot))
  n12 <- check "refuse-roster-mismatch" (linkDriverEmission jvmEmissionTwo ["LibA"] sampleBoot == Left "link: roster does not match emission: [\"LibA\"]")
  n13 <- check "refuse-dup-boot" (verifyLinkManifest sampleTwo [] ["Prelude", "Prelude"] == Left "link: duplicate boot module Prelude")
  n14 <- check "refuse-empty-boot" (verifyLinkManifest sampleTwo [] [""] == Left "link: boot module with empty name")
  putStrLn jvmLinkReceipt
  let oks = [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10, r11, r12, r13, r14, r15, r16, r17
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
            "unified Phase-B7 probe build failed:\n"
            + build.stderr.decode("utf-8", "replace")[-4000:]
        )
    proc = _run([str(probe)], timeout=120)
    text = proc.stdout.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "unified Phase-B7 probe failed:\n" + text[-4000:]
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
            "unified Phase-B7 linkmeta build failed:\n" + build.stderr[-4000:]
        )
    _Built.linkmeta = binary
    return binary


FIXTURE = DRIVER / "fixtures-link-metadata" / "Main.link.json"

B7_IDENTIFIERS = (
    "LinkReceipt", "verifyLinkManifest", "linkDriverEmission",
    "renderLinkReceipt", "linkDriverPlanOrdered", "driverLinkSelfCheck",
)


class UnifiedW166DriverCliTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w166-b7-"))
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
        self.assertEqual(int(m_assert.group(1)), 45)
        self.assertEqual(int(m_fail.group(1)), 0)
        self.assertEqual(int(m_skip.group(1)), 0)

    def test_regression_phase_b3_b4_b5_b6_contracts_preserved(self) -> None:
        """The Phase-B3/B4/B5/B6 plan/execution/leg/emission folds keep
        their exact outcomes under the new linking bridge."""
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
                     "ordered-emit-preserved"):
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

    def test_regression_jar_build_closure_materialized(self) -> None:
        """The ``native-jar-build`` seam closure resolves on disk: every
        ``-i`` dir in ``NATIVE_SEAM_INCLUDES`` exists in this checkout
        and the cross-directory modules ``SourceToJar.hs`` imports from
        outside ``driver/`` resolve to a file. This guards the
        sparse-checkout gap that broke the jar build with ``Could not
        find module 'FrontendWrapperSupport'`` even though the module
        is tracked in git."""
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        block = re.search(r"NATIVE_SEAM_INCLUDES := \\\n((?:.*\\\n)+)",
                          makefile)
        self.assertIsNotNone(block, "NATIVE_SEAM_INCLUDES block not found")
        assert block is not None
        includes = sorted(set(re.findall(r"-i(\S+)", block.group(1))))
        self.assertIn("native-hs/driver", includes)
        self.assertIn("native-hs/frontend-tools", includes)
        for inc in includes:
            self.assertTrue((ROOT / inc).is_dir(),
                            f"seam include missing on disk: {inc}")
        for module in ("FrontendExecBinding", "FrontendLinkerSupport",
                       "FrontendWrapperSupport"):
            hits = [inc for inc in includes
                    if (ROOT / inc / (module + ".hs")).is_file()]
            self.assertTrue(hits,
                            f"jar closure module missing on disk: {module}")

    # -- positive (+) leg ------------------------------------------------
    def test_positive_link_receipts(self) -> None:
        for name in ("link-jvm-receipt", "link-clr-receipt",
                     "link-wasmgc-receipt", "link-llvm-receipt",
                     "link-asm-receipt", "link-three-modules",
                     "link-receipt-renders"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_link_rendering(self) -> None:
        for name in ("link-selfcheck-all-ok",
                     "link-selfcheck-row-count", "link-selfcheck-names",
                     "link-matches-emission-roster",
                     "link-boot-import-admits",
                     "link-order-admits-sorted",
                     "link-caps-admit-legs"):
            self.assertIn(f"[PASS] {name}", self.output)
        self.assertIn(
            "link: -fjvm [jvm-bytecode] package=target-jvm-2m1b.jar "
            "home=2 boot=1 (JVM bytecode in .jar)",
            self.output)

    def test_positive_note_defined_once(self) -> None:
        """All four driver Notes live exactly once in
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
    def test_negative_link_refuses_closed(self) -> None:
        for name in ("refuse-serve-plan", "refuse-serve-mcp-plan",
                     "refuse-nocode-handbuilt", "refuse-nocode-plan-fold",
                     "refuse-empty-inputs", "refuse-dup-module",
                     "refuse-shadow-boot", "refuse-unknown-import",
                     "refuse-self-import", "refuse-unknown-edge",
                     "refuse-bad-order", "refuse-roster-mismatch",
                     "refuse-dup-boot", "refuse-empty-boot"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_negative_no_spawn_in_dispatch_path(self) -> None:
        """The linking bridge is structural: no process delegation or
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
        """The B7 bridge identifiers live only in
        ``InTreeMstgPipeline.hs``: the untouched siblings keep their
        Phase-B3/B4/B5/B6 contracts byte-identical."""
        for path in (DRIVER / "UnifiedBackend.hs",
                     DRIVER / "UnifiedCli.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            for token in B7_IDENTIFIERS:
                self.assertNotIn(token, src,
                                 f"{path.name} carries B7 identifier {token}")


if __name__ == "__main__":
    unittest.main()

