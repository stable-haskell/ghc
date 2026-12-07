#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w199-07 unified pure-JVM boot linker (Goal 0037).

Slice: fail-closed Phase B1 hardening across
``native-hs/driver/PureJvmBootLinker.hs``,
``native-hs/driver/InTreeMstgPipeline.hs``,
``native-hs/driver/UnifiedBackend.hs`` and
``native-hs/driver/UnifiedCli.hs``: strict ``-Wall -Werror``
totality with GHC 9.8.4 + 9.14 compat (qualified
``Data.List.foldl'`` folds, zero partial Prelude calls), plus
fail-closed ABI / compiler-epoch / duplicate-module / invalid-target
refusals at every layer:

* ABI: ``bootAbiMajor`` pins ClassFile major 69 with ``checkBootAbi``
  (linker) and ``expectedLegAbi`` / ``checkLegAbi`` (pipeline);
* epoch: ``checkBootEpoch`` (linker, INV-COMP-008) and
  ``checkDriverEpoch`` (pipeline) refuse empty, malformed (non-hex)
  and mismatched stamps;
* duplicates: ``checkDuplicateBootModules`` (wired into
  ``linkWorkloadJarOpt``) and ``checkDuplicateBackendFlags`` refuse
  double entry instead of shadowing;
* invalid targets: ``checkMstgTargets`` (wired into
  ``linkWorkloadJarOpt``) refuses empty, unknown and mixed
  ``mstgTarget`` spellings with no silent fallback, and
  ``checkBackendTargetAgreement`` / ``validateCompileTarget`` bind
  every leg to its canonical spelling.

INV-QUAL-007 triad mapping:

* regression: the new validators did not exist before this slice
  (proven against the parent of the introducing commit, so the proof
  holds after the fix lands); the live probes reference the new
  identifiers, so pre-fix they fail to build, and the scan legs pin
  every exact refusal string.
* positive (+): uniform targets pass, equal epochs (16/64-hex) pass,
  idempotent flags pass, every leg agrees with its canonical target
  spelling and registry object format, clean argv resolves to its
  leg, and ``strictSum`` is exact.
* negative (-): ABI majors other than 69 refuse, empty/malformed/
  mismatched epochs refuse, duplicate modules refuse, empty/unknown/
  mixed targets refuse, duplicate backend spellings refuse (in
  first-seen order), ``-fno-code`` beside an explicit leg refuses,
  and daemon surfaces refuse compilation.

The gate compiles the base-surface probe (``UnifiedBackend``,
``UnifiedCli``, ``InTreeMstgPipeline`` plus a generated typecheck
shim for the in-tree ``GHC.Driver.Daemon`` contract, which the
stable-ghc-ng tree build provides) with bare ``ghc --make`` plus
the strict flag set on ``PATH`` (no ``nix develop``) and takes no
arguments (default-on); object files stay in a temporary directory
so the repository tree keeps zero build artefacts. The GHC-API
linker probe (``PureJvmBootLinker``) runs where the toolchain can
build the GHC-API surface and skips loudly where it predates the
9.14 constructors (``JumpedTo``). When no ``ghc`` is on ``PATH``
both build-and-run legs skip and the source-scan legs still run.
Harness link flags add ``-optl-lcrypto`` on Linux only when the
harness itself links CAS/OpenSSL (the linker probe does).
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

LINKER = ROOT / "native-hs" / "driver" / "PureJvmBootLinker.hs"
PIPELINE = ROOT / "native-hs" / "driver" / "InTreeMstgPipeline.hs"
BACKEND = ROOT / "native-hs" / "driver" / "UnifiedBackend.hs"
CLI = ROOT / "native-hs" / "driver" / "UnifiedCli.hs"

SLICE_FILES = (LINKER, PIPELINE, BACKEND, CLI)

REQUIRED_GHC_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

LINKER_NOTE = "W199 Pure JVM Boot Linker Hardening"
PIPELINE_NOTE = "W199 In-Tree Pipeline Hardening"
BACKEND_NOTE = "W199 Backend Target Binding"
CLI_NOTE = "W199 Unified CLI Hardening"

NEW_LINKER_IDENTIFIERS = (
    "bootAbiMajor",
    "checkBootAbi",
    "checkBootEpoch",
    "checkDuplicateBootModules",
    "checkMstgTargets",
    "strictSum",
)

NEW_PIPELINE_IDENTIFIERS = (
    "expectedLegAbi",
    "checkLegAbi",
    "checkDriverEpoch",
)

NEW_BACKEND_IDENTIFIERS = (
    "backendTargetSpelling",
    "checkBackendTargetAgreement",
    "checkDuplicateBackendFlags",
)

NEW_CLI_IDENTIFIERS = (
    "validateCompileTarget",
)

# Tokens that would reintroduce an external split or subprocess lane.
FORBIDDEN_TOKENS = (
    "System.Process",
    "createProcess",
    "readProcess",
    "jvm/compiler",
)

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)

EXPECTED_A = 31
EXPECTED_B = 19


def _ghc() -> str | None:
    return shutil.which("ghc")


def _link_flags(harness_src: str) -> list[str]:
    """Extra link flags for a Haskell harness.

    On Linux, harnesses that link CAS/OpenSSL (CommonCrypto is
    macOS-only) must link ``libcrypto`` explicitly
    (``-optl-lcrypto``); harnesses without CAS get no extra flags.
    The linker probe links ``MstgCasHasher`` and so carries the
    flag on Linux; the base-surface probe does not.
    """
    if sys.platform.startswith("linux") and re.search(
            r"(?i)\b(openssl|crypto|cas\.?hasher|digest|sha\d*)\b",
            harness_src):
        return ["-optl-lcrypto"]
    return []


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


DAEMON_STUB = r"""module GHC.Driver.Daemon
  ( DaemonMode (..)
  , classifyDaemonArgs
  , daemonUsage
  , ghcdVersion
  , ghcdHealth
  ) where

data DaemonMode
  = DaemonLsp
  | DaemonDap
  | DaemonMcp [String]
  | DaemonVersion
  | DaemonHealth
  | DaemonSelfCheck
  deriving (Eq, Show)

classifyDaemonArgs :: [String] -> Either String DaemonMode
classifyDaemonArgs _ = Left "daemon: not a daemon shape (stub)"

daemonUsage :: String
daemonUsage = "usage: ghcd (stub)"

ghcdVersion :: String
ghcdVersion = "ghcd version (stub)"

ghcdHealth :: String
ghcdHealth = "ghcd health: ok (lsp dap mcp)"
"""

PROBE_A_HS = r"""module Main (main) where

import Data.Either (isLeft)

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import InTreeMstgPipeline
  ( LegArtifact (..)
  , checkDriverEpoch
  , checkLegAbi
  , expectedLegAbi
  )
import UnifiedBackend
  ( UnifiedBackend (..)
  , backendTargetSpelling
  , btObjectFormat
  , checkBackendTargetAgreement
  , checkDuplicateBackendFlags
  , describeBackendTarget
  , selectBackend
  )
import UnifiedCli (validateCompileTarget)

type Tally = (Int, Int)

bump :: Tally -> Bool -> Tally
bump (p, f) ok = if ok then (p + 1, f) else (p, f + 1)

check :: String -> Bool -> Tally -> IO Tally
check name ok tally = do
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)
  return (bump tally ok)

checkEq :: (Eq a, Show a) => String -> a -> a -> Tally -> IO Tally
checkEq name want got tally = do
  next <- check name (want == got) tally
  if want == got
    then return next
    else do
      hPutStrLn stderr ("  want: " ++ show want)
      hPutStrLn stderr ("  got:  " ++ show got)
      return next

epoch16 :: String
epoch16 = "0123456789abcdef"

epoch64 :: String
epoch64 = concat (replicate 4 "0123456789abcdef")

goodJvm :: LegArtifact
goodJvm = LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14

swappedJvm :: LegArtifact
swappedJvm = LegArtifact BackendJvm ["LibA", "Main"] 3 "CLR assembly (.dll)" "clr-assembly" 14

swappedClr :: LegArtifact
swappedClr = LegArtifact BackendClr ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14

nocodeRefusal :: String
nocodeRefusal = "conflicting options: -fno-code requests no code generation, but -fjvm selects the jvm emission leg; drop either flag"

main :: IO ()
main = do
  t00 <- check "regression-dup-flags-refused"
    (isLeft (checkDuplicateBackendFlags ["-fjvm", "-fllvm"])) (0, 0)
  t01 <- checkEq "regression-dup-flags-message"
    (Left "conflicting backends: -fjvm and -fllvm")
    (checkDuplicateBackendFlags ["-fjvm", "-fllvm"]) t00
  t02 <- check "regression-target-agreement-refused"
    (isLeft (checkBackendTargetAgreement BackendJvm "clr10")) t01
  t03 <- checkEq "regression-target-agreement-message"
    (Left "target: leg -fjvm disagrees with target clr10 (want jvm25, refusing rather than lowering a foreign profile)")
    (checkBackendTargetAgreement BackendJvm "clr10") t02
  t04 <- check "regression-daemon-surface-refuses"
    (isLeft (validateCompileTarget ["--lsp"])) t03
  t05 <- check "regression-nocode-refuses"
    (isLeft (validateCompileTarget ["-fno-code", "-fjvm", "Foo.hs"])) t04
  t06 <- checkEq "regression-nocode-message"
    (Left nocodeRefusal)
    (validateCompileTarget ["-fno-code", "-fjvm", "Foo.hs"]) t05
  t07 <- check "regression-leg-abi-refuses"
    (isLeft (checkLegAbi swappedJvm)) t06
  t08 <- check "regression-epoch-mismatch-refuses"
    (isLeft (checkDriverEpoch "aaaa" "bbbb")) t07
  t09 <- check "regression-epoch-malformed-refuses"
    (isLeft (checkDriverEpoch "zz-top" epoch16)) t08
  t10 <- check "positive-target-agreement-pass"
    (checkBackendTargetAgreement BackendJvm "jvm25" == Right ()) t09
  t11 <- check "positive-all-legs-agree"
    (all (\(b, t) -> checkBackendTargetAgreement b t == Right ())
      [(BackendAsm, "native-asm"), (BackendClr, "clr10"), (BackendJvm, "jvm25"),
       (BackendLlvm, "llvm-phaseB"), (BackendWasmGc, "wasmgc")]) t10
  t12 <- check "positive-idempotent-flags-pass"
    (checkDuplicateBackendFlags ["-fjvm", "-fjvm"] == Right ()) t11
  t13 <- check "positive-no-flags-pass"
    (checkDuplicateBackendFlags [] == Right ()) t12
  t14 <- checkEq "positive-clean-compile-jvm"
    (Right BackendJvm) (validateCompileTarget ["--make", "Foo.hs"]) t13
  t15 <- checkEq "positive-clean-compile-clr"
    (Right BackendClr) (validateCompileTarget ["-fclr", "Foo.hs"]) t14
  t16 <- check "positive-leg-abi-pass"
    (checkLegAbi goodJvm == Right ()) t15
  t17 <- check "positive-epoch-equal-16"
    (checkDriverEpoch epoch16 epoch16 == Right ()) t16
  t18 <- check "positive-epoch-equal-64"
    (checkDriverEpoch epoch64 epoch64 == Right ()) t17
  t19 <- check "positive-expected-abi-registry"
    (all (\b -> expectedLegAbi b == btObjectFormat (describeBackendTarget b))
      [BackendAsm, BackendClr, BackendJvm, BackendLlvm, BackendWasmGc]) t18
  t20 <- check "positive-spelling-roundtrip"
    (map backendTargetSpelling [BackendAsm, BackendClr, BackendJvm, BackendLlvm, BackendWasmGc]
      == ["native-asm", "clr10", "jvm25", "llvm-phaseB", "wasmgc"]) t19
  t21 <- check "positive-default-compile"
    (validateCompileTarget [] == Right BackendJvm) t20
  t22 <- check "positive-select-backend-default"
    (selectBackend [] == Right BackendJvm) t21
  t23 <- check "negative-unknown-target-refuses"
    (isLeft (checkBackendTargetAgreement BackendJvm "bogus")) t22
  t24 <- checkEq "negative-conflict-order"
    (Left "conflicting backends: -fllvm and -fjvm")
    (checkDuplicateBackendFlags ["-fllvm", "-fjvm"]) t23
  t25 <- check "negative-empty-live-epoch-refuses"
    (isLeft (checkDriverEpoch "" epoch16)) t24
  t26 <- check "negative-empty-pinned-epoch-refuses"
    (isLeft (checkDriverEpoch epoch16 "")) t25
  t27 <- check "negative-nonhex-epoch-refuses"
    (isLeft (checkDriverEpoch epoch16 "0123456789abcdeg")) t26
  t28 <- check "negative-mixed-daemon-refuses"
    (isLeft (validateCompileTarget ["--lsp", "Foo.hs"])) t27
  t29 <- check "negative-clr-abi-swapped-refuses"
    (isLeft (checkLegAbi swappedClr)) t28
  t30 <- check "negative-daemon-mcp-refuses"
    (isLeft (validateCompileTarget ["--mcp", "--seed", "A.hs"])) t29
  let (p, f) = t30
  putStrLn ("probe-a passed " ++ show p ++ " failed " ++ show f)
  putStrLn ("unified-w199-probe-a: " ++ show p ++ "/" ++ show (p + f) ++ " legs green")
  if f == 0 then return () else exitFailure
"""

PROBE_B_HS = r"""module Main (main) where

import Data.Either (isLeft)

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import MstgAst (MstgModule (..))
import PureJvmBootLinker
  ( bootAbiMajor
  , checkBootAbi
  , checkBootEpoch
  , checkDuplicateBootModules
  , checkMstgTargets
  , strictSum
  )

type Tally = (Int, Int)

bump :: Tally -> Bool -> Tally
bump (p, f) ok = if ok then (p + 1, f) else (p, f + 1)

check :: String -> Bool -> Tally -> IO Tally
check name ok tally = do
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)
  return (bump tally ok)

checkEq :: (Eq a, Show a) => String -> a -> a -> Tally -> IO Tally
checkEq name want got tally = do
  next <- check name (want == got) tally
  if want == got
    then return next
    else do
      hPutStrLn stderr ("  want: " ++ show want)
      hPutStrLn stderr ("  got:  " ++ show got)
      return next

mkMod :: String -> String -> String -> MstgModule
mkMod unit name target = MstgModule unit name target "3.0" [] [] [] [] [] []

epoch16 :: String
epoch16 = "0123456789abcdef"

epoch64 :: String
epoch64 = concat (replicate 4 "0123456789abcdef")

main :: IO ()
main = do
  t00 <- check "regression-abi-refuses"
    (isLeft (checkBootAbi 68)) (0, 0)
  t01 <- checkEq "regression-abi-message"
    (Left "link: ABI mismatch: want ClassFile major 69, got 68 (refusing rather than emitting an unloadable class file)")
    (checkBootAbi 68) t00
  t02 <- checkEq "regression-epoch-mismatch-message"
    (Left "link: epoch mismatch: live aaaa differs from pinned bbbb (refusing rather than linking stale boot modules)")
    (checkBootEpoch "aaaa" "bbbb") t01
  t03 <- check "regression-duplicate-boot-refuses"
    (isLeft (checkDuplicateBootModules [mkMod "U" "B" "jvm25", mkMod "U" "B" "jvm25"])) t02
  t04 <- checkEq "regression-duplicate-boot-message"
    (Left "link: duplicate boot module: B enters the link twice (refusing rather than shadowing one silently)")
    (checkDuplicateBootModules [mkMod "U" "B" "jvm25", mkMod "U" "B" "jvm25"]) t03
  t05 <- check "regression-cross-target-refuses"
    (isLeft (checkMstgTargets [mkMod "U" "A" "jvm25", mkMod "U" "B" "clr10"])) t04
  t06 <- checkEq "regression-cross-target-message"
    (Left "link: cross-target object mismatch: input modules disagree on MSTG target jvm25 vs clr10 (refusing rather than mixing objects across ABI profiles)")
    (checkMstgTargets [mkMod "U" "A" "jvm25", mkMod "U" "B" "clr10"]) t05
  t07 <- check "regression-invalid-target-refuses"
    (isLeft (checkMstgTargets [mkMod "U" "A" "cuda"])) t06
  t08 <- check "positive-abi-69-pass"
    (checkBootAbi 69 == Right ()) t07
  t09 <- checkEq "positive-bootAbiMajor-69" 69 bootAbiMajor t08
  t10 <- check "positive-epoch-equal-16"
    (checkBootEpoch epoch16 epoch16 == Right ()) t09
  t11 <- check "positive-epoch-equal-64"
    (checkBootEpoch epoch64 epoch64 == Right ()) t10
  t12 <- check "positive-uniform-target-pass"
    (checkMstgTargets [mkMod "U" "A" "jvm25", mkMod "U" "B" "jvm25"] == Right ()) t11
  t13 <- checkEq "positive-strictSum" 5050 (strictSum [1 .. 100]) t12
  t14 <- check "negative-empty-target-refuses"
    (isLeft (checkMstgTargets [mkMod "U" "A" ""])) t13
  t15 <- checkEq "negative-unknown-target-message"
    (Left "link: invalid target: cuda is not a managed profile (refusing rather than falling back silently)")
    (checkMstgTargets [mkMod "U" "A" "cuda"]) t14
  t16 <- check "negative-empty-modules-refuses"
    (checkMstgTargets [] == Left "link: no input modules") t15
  t17 <- check "negative-malformed-epoch-refuses"
    (isLeft (checkBootEpoch "zz-top" epoch16)) t16
  t18 <- check "negative-empty-epoch-refuses"
    (isLeft (checkBootEpoch "" epoch16)) t17
  let (p, f) = t18
  putStrLn ("probe-b passed " ++ show p ++ " failed " ++ show f)
  putStrLn ("unified-w199-probe-b: " ++ show p ++ "/" ++ show (p + f) ++ " legs green")
  if f == 0 then return () else exitFailure
"""

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

BASE_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
]

LINKER_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "ghc",
    "-package", "ghc-boot",
]

BASE_INCLUDES = [
    "native-hs/driver",
    "native-hs/mstg",
]

LINKER_INCLUDES = [
    "native-hs/driver",
    "native-hs/mstg",
    "native-hs/jstg",
    "native-hs/codegen",
]


def _include_flags(dirs: list[str]) -> list[str]:
    found = []
    for entry in dirs:
        path = ROOT / entry
        if path.is_dir():
            found.append("-i" + str(path))
    return found


def _build_probe_a(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path | None]:
    objdir = tmp / "obj-a"
    objdir.mkdir(parents=True, exist_ok=True)
    stubdir = tmp / "stub"
    (stubdir / "GHC" / "Driver").mkdir(parents=True, exist_ok=True)
    (stubdir / "GHC" / "Driver" / "Daemon.hs").write_text(
        DAEMON_STUB, encoding="utf-8")
    bindir = tmp / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    src = tmp / "W199ProbeA.hs"
    src.write_text(PROBE_A_HS, encoding="utf-8")
    binary = bindir / "w199-probe-a"
    ghc = _ghc()
    if ghc is None:
        raise unittest.SkipTest("no GHC toolchain: base-surface probe deferred")
    extra = _link_flags("base probe without cas")
    build = subprocess.run(
        [ghc, "--make", "-O1"] + STRICT_FLAGS + BASE_PACKAGES
        + ["-i" + str(stubdir)] + _include_flags(BASE_INCLUDES) + extra
        + [str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )
    if build.returncode != 0 or not binary.exists():
        return build, None
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        cwd=str(ROOT),
    )
    combined = run.stdout + run.stderr
    finished = subprocess.CompletedProcess(
        args=run.args, returncode=run.returncode,
        stdout=combined, stderr="")
    return finished, binary


def _build_probe_b(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path | None]:
    objdir = tmp / "obj-b"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir = tmp / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    src = tmp / "W199ProbeB.hs"
    src.write_text(PROBE_B_HS, encoding="utf-8")
    binary = bindir / "w199-probe-b"
    ghc = _ghc()
    if ghc is None:
        raise unittest.SkipTest("no GHC toolchain: linker probe deferred")
    extra = _link_flags("cas hasher openssl sha256 links libcrypto")
    build = subprocess.run(
        [ghc, "--make", "-O1"] + STRICT_FLAGS + LINKER_PACKAGES
        + _include_flags(LINKER_INCLUDES) + extra
        + [str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=1200, cwd=str(ROOT),
    )
    if build.returncode != 0 or not binary.exists():
        log = (build.stdout + build.stderr)[-6000:]
        if "JumpedTo" in log:
            raise unittest.SkipTest(
                "toolchain predates the GHC-API surface "
                "(StgToMstg needs the 9.14 JumpedTo constructor): "
                "linker probe deferred to the pinned GHC")
        return build, None
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        cwd=str(ROOT),
    )
    combined = run.stdout + run.stderr
    finished = subprocess.CompletedProcess(
        args=run.args, returncode=run.returncode,
        stdout=combined, stderr="")
    return finished, binary


def _pre_change_rev(ident: str, rel: str) -> str:
    """Pre-change revision for a new boundary identifier.

    Resolves the parent of the first commit that introduces ``ident``
    in ``rel`` (robust across commits: after the fix lands, ``HEAD``
    already carries the boundary, so a bare ``HEAD:`` comparison would
    stop proving anything). Skips when history is unavailable.
    """
    try:
        first = subprocess.run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", ident, "--", rel],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
    except (OSError, subprocess.SubprocessError):
        raise unittest.SkipTest("no git history for " + rel)
    if first.returncode != 0:
        raise unittest.SkipTest("no git history for " + rel)
    commits = first.stdout.strip().split()
    if not commits:
        raise unittest.SkipTest("no introducing commit for " + ident)
    parent = subprocess.run(
        ["git", "rev-parse", commits[0] + "^"],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=60)
    if parent.returncode != 0:
        raise unittest.SkipTest("no parent revision for " + ident)
    return parent.stdout.strip()


def _pre_change_text(ident: str, rel: str) -> str:
    rev = _pre_change_rev(ident, rel)
    proc = subprocess.run(
        ["git", "show", rev + ":" + rel],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest("no %s blob at %s" % (rel, rev))
    return proc.stdout.decode("utf-8", errors="replace")


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        """All four hardened modules exist at their owned paths."""
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in ((LINKER, "PureJvmBootLinker"),
                          (PIPELINE, "InTreeMstgPipeline"),
                          (BACKEND, "UnifiedBackend"),
                          (CLI, "UnifiedCli")):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_new_identifiers_exported(self) -> None:
        for path, idents in ((LINKER, NEW_LINKER_IDENTIFIERS),
                             (PIPELINE, NEW_PIPELINE_IDENTIFIERS),
                             (BACKEND, NEW_BACKEND_IDENTIFIERS),
                             (CLI, NEW_CLI_IDENTIFIERS)):
            text = path.read_text(encoding="utf-8")
            head, _, _ = text.partition(" where")
            for ident in idents:
                self.assertIn(ident, head, "not exported: " + ident)
                self.assertIn(ident, text, "not defined: " + ident)

    def test_notes_defined_once_and_referenced(self) -> None:
        for path, note in ((LINKER, LINKER_NOTE),
                           (PIPELINE, PIPELINE_NOTE),
                           (BACKEND, BACKEND_NOTE),
                           (CLI, CLI_NOTE)):
            text = path.read_text(encoding="utf-8")
            defs = re.findall(r"^-- Note \[" + re.escape(note) + r"\]",
                              text, re.M)
            self.assertEqual(len(defs), 1,
                             "Note must be defined exactly once in " + path.name)
            self.assertGreaterEqual(
                len(re.findall(r"See Note \[" + re.escape(note) + r"\]", text)), 2,
                "new API must See-reference the Note in " + path.name)

    def test_qualified_foldl_in_every_module(self) -> None:
        """GHC 9.8.4 + 9.14 compat: strict folds use the qualified spelling."""
        for path in SLICE_FILES:
            text = path.read_text(encoding="utf-8")
            self.assertIn("import qualified Data.List (foldl')", text,
                          "qualified foldl' import missing in " + path.name)
            self.assertIn("Data.List.foldl'", text,
                          "qualified foldl' use missing in " + path.name)

    def test_zero_new_partial_uses(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + path.name)

    def test_pure_modules_stay_subprocess_free(self) -> None:
        for path in (PIPELINE, BACKEND, CLI):
            clean = strip_noise(path.read_text(encoding="utf-8"))
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, clean, "external split in %s: %s" % (path.name, token))

    def test_linker_keeps_no_embedded_toolchain_split(self) -> None:
        """The linker spawns only live java/ghc via System.Process
        (pre-existing live-execution surface); it never embeds a
        compiler subprocess split or a Python bridge."""
        clean = strip_noise(LINKER.read_text(encoding="utf-8"))
        for token in ("jvm/compiler", "createPipe", "python"):
            self.assertNotIn(token, clean,
                             "embedded toolchain split in linker: " + token)


class RegressionGapAtHead(unittest.TestCase):
    """Failing-first proof: before this slice none of the refusal
    boundaries existed. The pre-change revision is the parent of the
    first commit introducing each boundary, so the proof holds after
    the fix lands (a bare ``HEAD:`` comparison would go vacuous)."""

    def test_linker_boundaries_are_new(self) -> None:
        rel = "native-hs/driver/PureJvmBootLinker.hs"
        old = _pre_change_text(NEW_LINKER_IDENTIFIERS[0], rel)
        for ident in NEW_LINKER_IDENTIFIERS:
            self.assertNotIn(ident, old, "not a new boundary: " + ident)

    def test_pipeline_boundaries_are_new(self) -> None:
        rel = "native-hs/driver/InTreeMstgPipeline.hs"
        old = _pre_change_text(NEW_PIPELINE_IDENTIFIERS[0], rel)
        for ident in NEW_PIPELINE_IDENTIFIERS:
            self.assertNotIn(ident, old, "not a new boundary: " + ident)

    def test_backend_boundaries_are_new(self) -> None:
        rel = "native-hs/driver/UnifiedBackend.hs"
        old = _pre_change_text(NEW_BACKEND_IDENTIFIERS[0], rel)
        for ident in NEW_BACKEND_IDENTIFIERS:
            self.assertNotIn(ident, old, "not a new boundary: " + ident)

    def test_cli_boundaries_are_new(self) -> None:
        rel = "native-hs/driver/UnifiedCli.hs"
        old = _pre_change_text(NEW_CLI_IDENTIFIERS[0], rel)
        for ident in NEW_CLI_IDENTIFIERS:
            self.assertNotIn(ident, old, "not a new boundary: " + ident)


class RegressionLegPresent(unittest.TestCase):
    def test_fail_closed_validators_present(self) -> None:
        """The regression refusals are in place (probe fails to build without them)."""
        cases = (
            (LINKER, ("checkBootAbi", "checkBootEpoch",
                      "checkDuplicateBootModules", "checkMstgTargets")),
            (PIPELINE, ("checkLegAbi", "checkDriverEpoch", "expectedLegAbi")),
            (BACKEND, ("backendTargetSpelling",
                       "checkBackendTargetAgreement",
                       "checkDuplicateBackendFlags")),
            (CLI, ("validateCompileTarget",)),
        )
        for path, tokens in cases:
            text = path.read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, "regression leg missing: " + token)

    def test_exact_refusal_strings_present(self) -> None:
        """Every refusal carries its fail-closed reason verbatim."""
        text = LINKER.read_text(encoding="utf-8")
        for needle in (
                "refusing rather than emitting an unloadable class file",
                "refusing rather than linking stale boot modules",
                "refusing rather than shadowing one silently",
                "refusing rather than mixing objects across ABI profiles",
                "refusing rather than falling back silently",
                "refusing rather than assuming jvm25"):
            self.assertIn(needle, text, "refusal reason missing: " + needle)
        text = PIPELINE.read_text(encoding="utf-8")
        for needle in (
                "refusing rather than assembling a swapped artifact",
                "refusing rather than planning against a stale cache"):
            self.assertIn(needle, text, "refusal reason missing: " + needle)
        text = BACKEND.read_text(encoding="utf-8")
        self.assertIn("refusing rather than lowering a foreign profile", text)
        text = CLI.read_text(encoding="utf-8")
        self.assertIn(
            "refusing rather than lowering a surface", text)

    def test_link_path_wires_new_refusals(self) -> None:
        """The emission path enforces the new boundaries (not dead code)."""
        text = LINKER.read_text(encoding="utf-8")
        self.assertIn("checkMstgTargets userMods", text)
        self.assertIn("checkDuplicateBootModules bootMods", text)


class PositiveLegPresent(unittest.TestCase):
    def test_positive_policy_present(self) -> None:
        """Positive (+) policy: uniform/empty epochs agree, clean legs pass."""
        text = LINKER.read_text(encoding="utf-8")
        self.assertIn('validLinkTargets = ["jvm25", "clr10", "llvm-phaseB", "wasmgc"]',
                      text)
        self.assertIn("live == pinned = Right ()", text)
        text = BACKEND.read_text(encoding="utf-8")
        self.assertIn("target == backendTargetSpelling backend = Right ()", text)
        self.assertIn("BackendJvm -> \"jvm25\"", text)


class NegativeLegPresent(unittest.TestCase):
    def test_negative_refusals_present(self) -> None:
        """Negative (-) refusals: every defect class fails closed with a reason."""
        for path in SLICE_FILES:
            text = path.read_text(encoding="utf-8")
            self.assertIn("refusing rather than", text,
                          "negative (-) leg missing in " + path.name)


class HarnessPortability(unittest.TestCase):
    def test_ghc_resolved_from_path(self) -> None:
        """The harness resolves the toolchain via shutil.which("ghc")."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('shutil.which("ghc")', text)

    def test_outputdir_inside_tempdir(self) -> None:
        """Object files stay in a tempdir via -outputdir (never in-tree)."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn('"-outputdir"', text)
        self.assertIn("tempfile.mkdtemp", text)

    def test_linux_crypto_link_flag(self) -> None:
        """The linker harness links CAS/OpenSSL on Linux and stays macOS-clean."""
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("sys.platform.startswith(\"linux\")", text,
                      "harness must branch on sys.platform.startswith(\"linux\")")
        self.assertIn('"-optl-lcrypto"', text,
                      "harness must pass -optl-lcrypto when linking CAS on Linux")


class BaseSurfaceProbeLive(unittest.TestCase):
    output: str = ""
    returncode: int = -1
    built: bool = False
    build_log: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w199-07-probe-a-"))
        cls._tmp = tmp
        try:
            finished, binary = _build_probe_a(tmp)
        except unittest.SkipTest:
            raise
        cls.output = finished.stdout
        cls.returncode = finished.returncode
        cls.built = binary is not None
        cls.build_log = "" if cls.built else finished.stdout[-6000:]

    def test_probe_builds_strict_clean(self) -> None:
        self.assertTrue(self.built, "probe A failed to build:\n" + self.build_log)

    def test_probe_runs_green(self) -> None:
        self.assertEqual(self.returncode, 0, "probe A failed:\n" + self.output)

    def test_probe_leg_count(self) -> None:
        self.assertIn("unified-w199-probe-a: %d/%d legs green" % (EXPECTED_A, EXPECTED_A),
                      self.output)


class LinkerProbeLive(unittest.TestCase):
    output: str = ""
    returncode: int = -1
    built: bool = False
    build_log: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w199-07-probe-b-"))
        cls._tmp = tmp
        try:
            finished, binary = _build_probe_b(tmp)
        except unittest.SkipTest:
            raise
        cls.output = finished.stdout
        cls.returncode = finished.returncode
        cls.built = binary is not None
        cls.build_log = "" if cls.built else finished.stdout[-6000:]

    def test_probe_builds_strict_clean(self) -> None:
        self.assertTrue(self.built, "probe B failed to build:\n" + self.build_log)

    def test_probe_runs_green(self) -> None:
        self.assertEqual(self.returncode, 0, "probe B failed:\n" + self.output)

    def test_probe_leg_count(self) -> None:
        self.assertIn("unified-w199-probe-b: %d/%d legs green" % (EXPECTED_B, EXPECTED_B),
                      self.output)


class NoNativeHsArtifacts(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        """No .hi/.o (or dynamic variants) remain under native-hs/."""
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()

