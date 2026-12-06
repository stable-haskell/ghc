# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase A2 (unified:multi-mode-cli).

The unified ``ghc`` driver had no multi-mode CLI: daemon-shaped argv
lived only inside ``GhcdMain.main``'s delegation target, the five
``-fjvm`` / ``-fllvm`` / ``-fasm`` / ``-fclr`` / ``-fwasmgc`` backend
spellings were unknown to any unified layer (so conflicting selections
could never refuse), and the strict fail-closed refusal of mixed
daemon/compiler shapes existed nowhere -- the lenient legacy fold
passes everything non-daemon through as ``RunCompiler``.

The fix lands the driver-owned half of Phase A2 without touching
``native-hs/ghcd/`` (owned by ``w155-slot-03``): the new
``UnifiedBackend`` stub registry (spelling, JVM default, conflict
refusal) and the ``UnifiedCli`` strict layer (``CompilerJob``,
``daemonTokens``/``hasDaemonToken``, ``classifyUnifiedEither``,
``compilerJobOf``) on top of the current ``master`` daemon contract.
Selection and dispatch are pure and total and spawn nothing
(INV-COMP-006); one classifier serves both spellings (INV-COMP-007).

Reconcile note: the pre-rebase A2 draft (``9e9123ed5``) also carried a
``DaemonSupervisor`` mode inside ``GHC.Driver.Daemon`` plus a
``--daemon`` usage spelling. That contract lives in ``native-hs/ghcd/``
and stays out of this slice: against the current ``master`` daemon
contract a bare ``--daemon`` is refused at the daemon layer, the
legacy ``classifyUnifiedArgs`` keeps its Phase-A passthrough shape
(``--daemon`` answers ``RunCompiler ["--daemon"]``), and the strict
``classifyUnifiedEither`` answers ``Left`` usage for it. The
``--daemon`` supervisor body itself arrives with Phase B.

Regression: the exact pre-fix gaps now hold. The lenient legacy fold
still serves every daemon shape in-process and still passes compiler
argv (including a bare ``--daemon`` token) through untouched, so the
Phase-A contract keeps holding byte-for-byte; the new backend
registry resolves its five spellings with the JVM default; and the
strict layer folds daemon shapes to ``Right (RunDaemon _)`` while
mixed shapes refuse.

Positive (+): valid boundary and real-corpus shapes classify end to
end through the real compiled modules. ``--mcp`` with zero, one, and
many ``--seed FILE`` pairs preserves order; each ``-f`` stub selects
its leg; no flag selects the JVM default; a repeated identical flag
stays idempotent; unknown ``-f`` flags (``-fno-code``) stay ordinary
compiler flags; ``unifiedVersion``/``unifiedUsage`` are byte-identical
to the daemon contract strings; clean compiler argv (``--make``,
``-O2 -c``) passes through untouched under both layers with its
backend resolved by ``compilerJobOf``.

Negative (-): malformed shapes refuse fail-closed and
deterministically. Combined modes, daemon flags beside compiler
operands, bare/dangling/non-``--seed`` ``--mcp`` operands, a bare
``--daemon``, and two distinct backend stubs all answer ``Left``
(usage for mixed modes, a naming diagnostic for backend conflicts)
under exception guard, so a throw would fail the leg instead of
escaping; the dispatch path contains no process spawn and no Python
interpreter dependency.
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
GHCD = ROOT / "native-hs" / "ghcd"
DRIVER = ROOT / "native-hs" / "driver"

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

import Control.Exception (SomeException, evaluate, try)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GHC.Driver.Daemon
  ( DaemonMode (..)
  , classifyDaemonArgs
  , daemonUsage
  , ghcdHealth
  , ghcdVersion
  , mcpProtocolVersion
  , seedsOf
  )
import UnifiedBackend
  ( UnifiedBackend (..)
  , allBackends
  , backendFlag
  , defaultBackend
  , selectBackend
  )
import UnifiedCli
  ( CompilerJob (..)
  , UnifiedCmd (..)
  , classifyUnifiedArgs
  , classifyUnifiedEither
  , compilerJobOf
  , hasDaemonToken
  , unifiedUsage
  , unifiedVersion
  )

guardUnified :: [String] -> IO (Either String UnifiedCmd)
guardUnified args = do
  outcome <- try (evaluate (classifyUnifiedEither args)) ::
    IO (Either SomeException (Either String UnifiedCmd))
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return value

guardLegacy :: [String] -> IO (Either String UnifiedCmd)
guardLegacy args = do
  outcome <- try (evaluate (classifyUnifiedArgs args)) ::
    IO (Either SomeException UnifiedCmd)
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return (Right value)

guardJob :: [String] -> IO (Either String CompilerJob)
guardJob args = do
  outcome <- try (evaluate (compilerJobOf args)) ::
    IO (Either SomeException (Either String CompilerJob))
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return value

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

isUnifiedUsageLeft :: Either String UnifiedCmd -> Bool
isUnifiedUsageLeft (Left u) = u == unifiedUsage
isUnifiedUsageLeft (Right _) = False

isAnyUnifiedLeft :: Either String UnifiedCmd -> Bool
isAnyUnifiedLeft (Left _) = True
isAnyUnifiedLeft (Right _) = False

main :: IO ()
main = do
  -- regression: the lenient legacy fold is preserved byte-for-byte
  -- (Phase-A contract): daemon shapes fold in-process, everything
  -- else -- including a bare --daemon token, which the master daemon
  -- contract refuses -- passes through as RunCompiler argv.
  r01 <- check "legacy-daemon-lsp"
    (classifyUnifiedArgs ["--lsp"] == RunDaemon DaemonLsp)
  r02 <- check "legacy-daemon-dap"
    (classifyUnifiedArgs ["--dap"] == RunDaemon DaemonDap)
  r03 <- check "legacy-daemon-mcp-bare"
    (classifyUnifiedArgs ["--mcp"] == RunDaemon (DaemonMcp []))
  r04 <- check "legacy-daemon-version"
    (classifyUnifiedArgs ["--version"] == RunDaemon DaemonVersion)
  r05 <- check "legacy-daemon-health"
    (classifyUnifiedArgs ["--health"] == RunDaemon DaemonHealth)
  r06 <- check "legacy-daemon-self-check"
    (classifyUnifiedArgs ["--self-check"] == RunDaemon DaemonSelfCheck)
  r07 <- check "legacy-unified-lsp"
    (classifyUnifiedArgs ["--lsp"] == RunDaemon DaemonLsp)
  r08 <- check "legacy-unified-dap"
    (classifyUnifiedArgs ["--dap"] == RunDaemon DaemonDap)
  r09 <- check "legacy-unified-mcp-seed"
    (classifyUnifiedArgs ["--mcp", "--seed", "A.hs"] == RunDaemon (DaemonMcp ["A.hs"]))
  r10 <- check "legacy-unified-version"
    (classifyUnifiedArgs ["--version"] == RunDaemon DaemonVersion)
  r11 <- check "legacy-unified-health"
    (classifyUnifiedArgs ["--health"] == RunDaemon DaemonHealth)
  r12 <- check "legacy-unified-self-check"
    (classifyUnifiedArgs ["--self-check"] == RunDaemon DaemonSelfCheck)
  r13 <- check "legacy-compiler-passthrough"
    (classifyUnifiedArgs ["--make", "Foo.hs"] == RunCompiler ["--make", "Foo.hs"])
  r14 <- check "legacy-backend-flag-passthrough"
    (classifyUnifiedArgs ["-fjvm", "Foo.hs"] == RunCompiler ["-fjvm", "Foo.hs"])
  r15 <- check "legacy-daemon-token-is-compiler"
    (classifyUnifiedArgs ["--daemon"] == RunCompiler ["--daemon"])
  -- positive: seeds, identity strings, backend stubs, strict fold,
  -- and compiler jobs classify end to end.
  p01 <- check "seeds-order"
    (classifyDaemonArgs ["--mcp", "--seed", "B.hs", "--seed", "A.hs"]
      == Right (DaemonMcp ["B.hs", "A.hs"]))
  p02 <- check "seedsOf-pair"
    (seedsOf ["--seed", "x", "--seed", "y"] == Just ["x", "y"])
  p03 <- check "version-identity" (unifiedVersion == ghcdVersion)
  p04 <- check "usage-identity" (unifiedUsage == daemonUsage)
  p05 <- check "version-bytes"
    (ghcdVersion == "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)")
  p06 <- check "health-bytes"
    (ghcdHealth == "ghcd health: ok (lsp dap mcp)")
  p07 <- check "usage-bytes"
    (daemonUsage == "usage: ghcd (--lsp | --dap | --mcp [--seed FILE]... | --version | --health | --self-check)")
  p08 <- check "mcp-protocol" (mcpProtocolVersion == "2025-06-18")
  p09 <- check "backend-jvm" (selectBackend ["-fjvm"] == Right BackendJvm)
  p10 <- check "backend-llvm" (selectBackend ["-fllvm"] == Right BackendLlvm)
  p11 <- check "backend-asm" (selectBackend ["-fasm"] == Right BackendAsm)
  p12 <- check "backend-clr" (selectBackend ["-fclr"] == Right BackendClr)
  p13 <- check "backend-wasmgc" (selectBackend ["-fwasmgc"] == Right BackendWasmGc)
  p14 <- check "backend-default" (selectBackend [] == Right defaultBackend)
  p15 <- check "backend-default-is-jvm" (defaultBackend == BackendJvm)
  p16 <- check "backend-idempotent"
    (selectBackend ["-fjvm", "-O2", "-fjvm"] == Right BackendJvm)
  p17 <- check "backend-flags-roundtrip"
    (map backendFlag allBackends == ["-fasm", "-fclr", "-fjvm", "-fllvm", "-fwasmgc"])
  p18 <- check "strict-daemon-lsp"
    (classifyUnifiedEither ["--lsp"] == Right (RunDaemon DaemonLsp))
  p19 <- check "strict-daemon-dap"
    (classifyUnifiedEither ["--dap"] == Right (RunDaemon DaemonDap))
  p20 <- check "strict-daemon-mcp-seed"
    (classifyUnifiedEither ["--mcp", "--seed", "A.hs"]
      == Right (RunDaemon (DaemonMcp ["A.hs"])))
  p21 <- check "strict-daemon-version"
    (classifyUnifiedEither ["--version"] == Right (RunDaemon DaemonVersion))
  p22 <- check "strict-daemon-health"
    (classifyUnifiedEither ["--health"] == Right (RunDaemon DaemonHealth))
  p23 <- check "strict-daemon-self-check"
    (classifyUnifiedEither ["--self-check"] == Right (RunDaemon DaemonSelfCheck))
  p24 <- check "strict-compiler-passthrough"
    (classifyUnifiedEither ["--make", "Foo.hs"]
      == Right (RunCompiler ["--make", "Foo.hs"]))
  p25 <- check "strict-backend-flag-preserved"
    (classifyUnifiedEither ["-fjvm", "Foo.hs"]
      == Right (RunCompiler ["-fjvm", "Foo.hs"]))
  p26 <- check "strict-compiler-keeps-argv"
    (classifyUnifiedEither ["-O2", "-c", "Foo.hs", "-o", "Foo.o", "-fllvm"]
      == Right (RunCompiler ["-O2", "-c", "Foo.hs", "-o", "Foo.o", "-fllvm"]))
  p27 <- check "strict-unknown-f-passthrough"
    (classifyUnifiedEither ["-fno-code", "Foo.hs"]
      == Right (RunCompiler ["-fno-code", "Foo.hs"]))
  p28 <- check "strict-compiler-empty"
    (classifyUnifiedEither [] == Right (RunCompiler []))
  p29 <- check "job-backend-llvm"
    (compilerJobOf ["-O2", "-c", "Foo.hs", "-fllvm"]
      == Right (CompilerJob BackendLlvm ["-O2", "-c", "Foo.hs", "-fllvm"]))
  p30 <- check "job-default"
    (compilerJobOf ["--make", "Foo.hs"]
      == Right (CompilerJob defaultBackend ["--make", "Foo.hs"]))
  p31 <- check "job-empty"
    (compilerJobOf [] == Right (CompilerJob defaultBackend []))
  p32 <- check "daemon-token-true" (hasDaemonToken ["--lsp", "x"] == True)
  p33 <- check "daemon-token-false" (hasDaemonToken ["-O2", "Foo.hs"] == False)
  -- negative: every malformed shape refuses under exception guard.
  n01 <- guardUnified ["--lsp", "--dap"] >>= check "refuse-combined" . isUnifiedUsageLeft
  n02 <- guardUnified ["--daemon", "--lsp"] >>= check "refuse-daemon-lsp" . isUnifiedUsageLeft
  n03 <- guardUnified ["--lsp", "extra"] >>= check "refuse-positional" . isUnifiedUsageLeft
  n04 <- guardUnified ["--seed", "x"] >>= check "refuse-bare-seed" . isUnifiedUsageLeft
  n05 <- guardUnified ["--mcp", "--seed"] >>= check "refuse-dangling-seed" . isUnifiedUsageLeft
  n06 <- guardUnified ["--mcp", "--bogus"] >>= check "refuse-mcp-flag" . isUnifiedUsageLeft
  n07 <- guardUnified ["--mcp", "file.hs"] >>= check "refuse-mcp-positional" . isUnifiedUsageLeft
  n08 <- guardUnified ["--version", "--health"] >>= check "refuse-probe-combo" . isUnifiedUsageLeft
  n09 <- guardUnified ["--version", "extra"] >>= check "refuse-probe-extra" . isUnifiedUsageLeft
  n10 <- guardUnified ["--lsp", "Foo.hs"] >>= check "refuse-lsp-with-file" . isUnifiedUsageLeft
  n11 <- guardUnified ["--mcp", "-fjvm"] >>= check "refuse-mcp-with-backend" . isUnifiedUsageLeft
  n12 <- guardUnified ["--daemon", "-O2"] >>= check "refuse-daemon-with-flag" . isUnifiedUsageLeft
  n13 <- guardUnified ["-O2", "--version"] >>= check "refuse-compile-daemon-mix" . isUnifiedUsageLeft
  n14 <- guardUnified ["--dap", "--seed", "x"] >>= check "refuse-dap-seed" . isUnifiedUsageLeft
  n15 <- guardUnified ["--mcp", "--seed", "a", "--seed"]
    >>= check "refuse-trailing-seed" . isUnifiedUsageLeft
  n16 <- guardUnified ["--daemon"] >>= check "refuse-bare-daemon" . isUnifiedUsageLeft
  n17 <- guardUnified ["-fjvm", "-fllvm"] >>= check "refuse-backend-conflict" . isAnyUnifiedLeft
  n18 <- guardUnified ["-fasm", "-fclr", "-fwasmgc"]
    >>= check "refuse-backend-conflict3" . isAnyUnifiedLeft
  n19 <- check "refuse-backend-message"
    (selectBackend ["-fjvm", "-fllvm"] == Left "conflicting backends: -fjvm and -fllvm")
  n20 <- guardJob ["-fjvm", "-fllvm"] >>= check "refuse-job-conflict" . either (const True) (const False)
  n21 <- guardLegacy ["--lsp", "--bogus"] >>= check "legacy-total-under-guard" . either (const False) (const True)
  let oks = [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10, r11, r12, r13, r14, r15
            ,p01, p02, p03, p04, p05, p06, p07, p08, p09, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31, p32, p33
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11, n12, n13, n14, n15, n16, n17, n18, n19, n20, n21]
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


def _run(args: list[str], timeout: int) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(args, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=timeout, check=False)


def _code_lines(path: Path) -> list[str]:
    """Lines that are not full-line ``--`` comments (doc prose may name
    the removed dependency without depending on it)."""
    out = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.lstrip().startswith("--"):
            continue
        out.append(line)
    return out


class UnifiedPhaseA2CliTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w147-a2-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir(parents=True, exist_ok=True)
        cls.probe = cls.tmp / "probe"
        build = _run(
            [cls.ghc, "--make", *STRICT_FLAGS,
             "-inative-hs/ghcd", "-inative-hs/driver",
             str(cls.tmp / "Main.hs"),
             "-outputdir", str(outdir), "-o", str(cls.probe)],
            timeout=300,
        )
        if build.returncode != 0:
            raise AssertionError(
                "unified Phase-A2 probe build failed:\n"
                + build.stderr.decode("utf-8", "replace")[-4000:]
            )
        proc = _run([str(cls.probe)], timeout=120)
        text = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError(
                "unified Phase-A2 probe failed:\n" + text[-4000:]
                + proc.stderr.decode("utf-8", "replace")[-2000:]
            )
        cls.output = text

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _count(self, prefix: str) -> int:
        return len([ln for ln in self.output.splitlines()
                    if ln.startswith(prefix)])

    # -- regression leg -------------------------------------------------
    def test_regression_probe_green(self) -> None:
        m_assert = re.search(r"^assertions: (\d+)", self.output, re.M)
        m_fail = re.search(r"^failures: (\d+)", self.output, re.M)
        m_skip = re.search(r"^skips: (\d+)", self.output, re.M)
        self.assertIsNotNone(m_assert, "probe did not report assertions")
        self.assertIsNotNone(m_fail, "probe did not report failures")
        self.assertIsNotNone(m_skip, "probe did not report skips")
        assert m_assert and m_fail and m_skip
        self.assertGreaterEqual(int(m_assert.group(1)), 69)
        self.assertEqual(int(m_fail.group(1)), 0)
        self.assertEqual(int(m_skip.group(1)), 0)

    def test_regression_legacy_fold_preserved(self) -> None:
        """The Phase-A lenient fold keeps holding byte-for-byte: daemon
        shapes fold in-process, compiler argv (including a bare
        ``--daemon`` token) passes through untouched."""
        for name in ("legacy-daemon-lsp", "legacy-daemon-dap",
                     "legacy-daemon-mcp-bare", "legacy-daemon-version",
                     "legacy-daemon-health", "legacy-daemon-self-check",
                     "legacy-unified-lsp", "legacy-unified-dap",
                     "legacy-unified-mcp-seed", "legacy-unified-version",
                     "legacy-unified-health", "legacy-unified-self-check",
                     "legacy-compiler-passthrough",
                     "legacy-backend-flag-passthrough",
                     "legacy-daemon-token-is-compiler"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_regression_split_driver_eliminated(self) -> None:
        """One classifier serves both spellings; the dispatch layer
        references no external binary, spawn, or interpreter."""
        cli_src = (DRIVER / "UnifiedCli.hs").read_text(encoding="utf-8")
        self.assertIn("classifyUnifiedEither", cli_src)
        self.assertIn("compilerJobOf", cli_src)
        self.assertIn("RunDaemon", cli_src)
        self.assertIn("RunCompiler", cli_src)
        backend_src = (DRIVER / "UnifiedBackend.hs").read_text(
            encoding="utf-8")
        self.assertIn("selectBackend", backend_src)
        for path in (DRIVER / "UnifiedCli.hs",
                     DRIVER / "UnifiedBackend.hs"):
            code = "\n".join(_code_lines(path))
            self.assertNotRegex(code, r"(?m)^import System\.Process",
                                f"{path.name} spawns processes")
            for token in ("createProcess", "readProcess", "callProcess",
                          "spawnProcess", "readCreateProcess", "callCommand",
                          "spawnCommand", "subprocess", "System.Process"):
                self.assertNotIn(token.lower(), code.lower(),
                                 f"{path.name} references {token}")
            self.assertNotIn("python", code.lower(),
                             f"{path.name} references a Python interpreter")

    # -- positive (+) leg ------------------------------------------------
    def test_positive_shapes_classify(self) -> None:
        for name in ("seeds-order", "seedsOf-pair", "version-identity",
                     "usage-identity", "version-bytes", "health-bytes",
                     "usage-bytes", "mcp-protocol", "backend-jvm",
                     "backend-llvm", "backend-asm", "backend-clr",
                     "backend-wasmgc", "backend-default",
                     "backend-default-is-jvm", "backend-idempotent",
                     "backend-flags-roundtrip", "strict-daemon-lsp",
                     "strict-daemon-dap", "strict-daemon-mcp-seed",
                     "strict-daemon-version", "strict-daemon-health",
                     "strict-daemon-self-check", "strict-compiler-passthrough",
                     "strict-backend-flag-preserved",
                     "strict-compiler-keeps-argv",
                     "strict-unknown-f-passthrough", "strict-compiler-empty",
                     "job-backend-llvm", "job-default", "job-empty",
                     "daemon-token-true", "daemon-token-false"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_backend_stubs_pinned(self) -> None:
        backend_src = (DRIVER / "UnifiedBackend.hs").read_text(
            encoding="utf-8")
        for flag in ('"-fjvm"', '"-fllvm"', '"-fasm"', '"-fclr"',
                      '"-fwasmgc"'):
            self.assertIn(flag, backend_src)
        self.assertIn("defaultBackend = BackendJvm", backend_src)

    # -- negative (-) leg -------------------------------------------------
    def test_negative_shapes_refuse_closed(self) -> None:
        for name in ("refuse-combined",
                     "refuse-daemon-lsp", "refuse-positional",
                     "refuse-bare-seed", "refuse-dangling-seed",
                     "refuse-mcp-flag", "refuse-mcp-positional",
                     "refuse-probe-combo", "refuse-probe-extra",
                     "refuse-lsp-with-file", "refuse-mcp-with-backend",
                     "refuse-daemon-with-flag", "refuse-compile-daemon-mix",
                     "refuse-dap-seed", "refuse-trailing-seed",
                     "refuse-bare-daemon", "refuse-backend-conflict",
                     "refuse-backend-conflict3", "refuse-backend-message",
                     "refuse-job-conflict", "legacy-total-under-guard"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_negative_no_spawn_in_dispatch_path(self) -> None:
        """The fold is structural: no process spawn or Python dependency
        in the dispatch code (comments excluded)."""
        for path in (DRIVER / "UnifiedCli.hs",
                     DRIVER / "UnifiedBackend.hs"):
            code = "\n".join(_code_lines(path))
            self.assertNotRegex(code, r"(?m)^import System\.Process",
                                f"{path.name} spawns processes")
            for token in ("createProcess", "readProcess", "callProcess",
                          "spawnProcess", "readCreateProcess", "callCommand",
                          "spawnCommand", "subprocess", "System.Process"):
                self.assertNotIn(token.lower(), code.lower(),
                                 f"{path.name} references {token}")


if __name__ == "__main__":
    unittest.main()
