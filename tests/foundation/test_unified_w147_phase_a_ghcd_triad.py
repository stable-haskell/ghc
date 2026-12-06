# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase A (unified:fold-ghcd-into-ghc).

The resident daemon argv contract lived only inside ``GhcdMain.main``'s
private case analysis: no reusable module existed, the unified ``ghc``
driver had no daemon dispatch at all, and serving ``--lsp`` / ``--dap`` /
``--mcp`` required the external ``ghcd`` binary split. The fix extracts
the single-source ``GHC.Driver.Daemon`` contract (``native-hs/ghcd``)
plus the in-process ``UnifiedCli`` dispatch (``native-hs/driver``) and
rewires ``GhcdMain`` to delegate to it, so ``ghc --lsp`` (and friends)
classify to the same in-process mode as ``ghcd --lsp`` with
byte-identical identity strings and zero classifier duplication.

Regression: the exact pre-fix gap now holds. Every legacy ``ghcd``
shape classifies through the shared contract, and every one of those
shapes classifies to ``RunDaemon`` under the unified ``ghc`` dispatch
(pre-fix: no unified classifier existed, so the fold is pinned, not
assumed). ``GhcdMain`` carries no local copies of the version, health,
usage, protocol, or seed parsers.

Positive (+): valid boundary and real-corpus shapes classify end to
end through the real compiled modules. ``--mcp`` with zero, one, and
many ``--seed FILE`` pairs preserves order; ``unifiedVersion`` and
``unifiedUsage`` are byte-identical to the daemon contract strings;
non-daemon argv (``--make``, ``-O2 -c``, empty argv) passes through to
``RunCompiler`` untouched for the in-process compile pipeline.

Negative (-): malformed shapes refuse fail-closed and deterministically.
Unknown flags, combined modes, extra positionals, a bare ``--seed``
without ``--mcp``, dangling ``--seed`` operands, non-``--seed``
``--mcp`` operands, and the bare ``--daemon`` supervisor token all
answer ``Left daemonUsage`` (never a throw, never a silent dispatch);
the unified layer maps non-daemon argv to ``RunCompiler`` without
spawning anything (no ``System.Process``, no Python interpreter in the
dispatch path). The harness evaluates every refusal under exception
guard so a throw would fail the leg instead of escaping.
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
import UnifiedCli
  ( UnifiedCmd (..)
  , classifyUnifiedArgs
  , unifiedUsage
  , unifiedVersion
  )

totalRefusal :: [String] -> IO (Either String DaemonMode)
totalRefusal args = try (evaluate (classifyDaemonArgs args)) >>= either
  (\e -> return (Left ("threw: " ++ show (e :: SomeException))))
  return

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

isLeftUsage :: Either String DaemonMode -> Bool
isLeftUsage (Left u) = u == daemonUsage
isLeftUsage (Right _) = False

main :: IO ()
main = do
  -- regression: every legacy ghcd shape classifies (the pre-fix
  -- private case analysis, now the shared contract).
  r01 <- check "daemon-lsp" (classifyDaemonArgs ["--lsp"] == Right DaemonLsp)
  r02 <- check "daemon-dap" (classifyDaemonArgs ["--dap"] == Right DaemonDap)
  r03 <- check "daemon-mcp-bare" (classifyDaemonArgs ["--mcp"] == Right (DaemonMcp []))
  r04 <- check "daemon-version" (classifyDaemonArgs ["--version"] == Right DaemonVersion)
  r05 <- check "daemon-health" (classifyDaemonArgs ["--health"] == Right DaemonHealth)
  r06 <- check "daemon-self-check" (classifyDaemonArgs ["--self-check"] == Right DaemonSelfCheck)
  -- regression: the unified ghc fold serves daemon shapes in-process.
  r07 <- check "unified-lsp" (classifyUnifiedArgs ["--lsp"] == RunDaemon DaemonLsp)
  r08 <- check "unified-dap" (classifyUnifiedArgs ["--dap"] == RunDaemon DaemonDap)
  r09 <- check "unified-mcp-seed"
    (classifyUnifiedArgs ["--mcp", "--seed", "A.hs"] == RunDaemon (DaemonMcp ["A.hs"]))
  r10 <- check "unified-version" (classifyUnifiedArgs ["--version"] == RunDaemon DaemonVersion)
  r11 <- check "unified-health" (classifyUnifiedArgs ["--health"] == RunDaemon DaemonHealth)
  r12 <- check "unified-self-check"
    (classifyUnifiedArgs ["--self-check"] == RunDaemon DaemonSelfCheck)
  r13 <- check "unified-compiler-passthrough"
    (classifyUnifiedArgs ["--make", "Foo.hs"] == RunCompiler ["--make", "Foo.hs"])
  -- positive: seed order, identity strings, compiler passthrough.
  p01 <- check "seeds-order"
    (classifyDaemonArgs ["--mcp", "--seed", "B.hs", "--seed", "A.hs"]
      == Right (DaemonMcp ["B.hs", "A.hs"]))
  p02 <- check "seedsOf-pair" (seedsOf ["--seed", "x", "--seed", "y"] == Just ["x", "y"])
  p03 <- check "version-identity" (unifiedVersion == ghcdVersion)
  p04 <- check "usage-identity" (unifiedUsage == daemonUsage)
  p05 <- check "version-bytes"
    (ghcdVersion == "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)")
  p06 <- check "health-bytes" (ghcdHealth == "ghcd health: ok (lsp dap mcp)")
  p07 <- check "usage-bytes"
    (daemonUsage == "usage: ghcd (--lsp | --dap | --mcp [--seed FILE]... | --version | --health | --self-check)")
  p08 <- check "mcp-protocol" (mcpProtocolVersion == "2025-06-18")
  p09 <- check "compiler-argv-intact"
    (classifyUnifiedArgs ["-O2", "-c", "Foo.hs", "-o", "Foo.o"]
      == RunCompiler ["-O2", "-c", "Foo.hs", "-o", "Foo.o"])
  p10 <- check "compiler-empty" (classifyUnifiedArgs [] == RunCompiler [])
  -- negative: every malformed shape refuses with exactly the usage line.
  n01 <- totalRefusal ["--bogus"] >>= check "refuse-unknown" . isLeftUsage
  n02 <- totalRefusal ["--lsp", "--dap"] >>= check "refuse-combined" . isLeftUsage
  n03 <- totalRefusal ["--lsp", "extra"] >>= check "refuse-positional" . isLeftUsage
  n04 <- totalRefusal ["--seed", "x"] >>= check "refuse-bare-seed" . isLeftUsage
  n05 <- totalRefusal ["--mcp", "--seed"] >>= check "refuse-dangling-seed" . isLeftUsage
  n06 <- totalRefusal ["--mcp", "--bogus"] >>= check "refuse-mcp-flag" . isLeftUsage
  n07 <- totalRefusal ["--mcp", "file.hs"] >>= check "refuse-mcp-positional" . isLeftUsage
  n08 <- totalRefusal ["--version", "--health"] >>= check "refuse-probe-combo" . isLeftUsage
  n09 <- totalRefusal ["--version", "extra"] >>= check "refuse-probe-extra" . isLeftUsage
  n10 <- totalRefusal [""] >>= check "refuse-empty-flag" . isLeftUsage
  n11 <- totalRefusal ["--daemon"] >>= check "refuse-bare-daemon" . isLeftUsage
  n12 <- totalRefusal ["--mcp", "--seed", "a", "--seed"]
    >>= check "refuse-trailing-seed" . isLeftUsage
  n13 <- totalRefusal ["--dap", "--seed", "x"] >>= check "refuse-dap-seed" . isLeftUsage
  n14 <- check "refuse-carries-usage"
    (classifyDaemonArgs ["--bogus"] == Left daemonUsage)
  n15 <- check "unified-daemon-token-is-compiler"
    (classifyUnifiedArgs ["--daemon"] == RunCompiler ["--daemon"])
  let oks = [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10, r11, r12, r13
            ,p01, p02, p03, p04, p05, p06, p07, p08, p09, p10
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11, n12, n13, n14, n15]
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


class UnifiedPhaseAGhcdTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w147-"))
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
                "unified Phase-A probe build failed:\n"
                + build.stderr.decode("utf-8", "replace")[-4000:]
            )
        proc = _run([str(cls.probe)], timeout=120)
        text = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError(
                "unified Phase-A probe failed:\n" + text[-4000:]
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
        self.assertGreaterEqual(int(m_assert.group(1)), 38)
        self.assertEqual(int(m_fail.group(1)), 0)
        self.assertEqual(int(m_skip.group(1)), 0)

    def test_regression_ghcd_main_delegates(self) -> None:
        """GhcdMain owns no classifier or string copies: exactly one
        definition site (the Daemon contract) plus delegation."""
        main_src = (GHCD / "GhcdMain.hs").read_text(encoding="utf-8")
        self.assertIn("import GHC.Driver.Daemon", main_src)
        self.assertIn("classifyDaemonArgs args", main_src)
        for dup in ("ghcdVersion =", "ghcdHealth =",
                    "mcpProtocolVersion =", "usage =",
                    "seedsOf [] ="):
            self.assertNotIn(dup, main_src,
                             f"GhcdMain still defines its own copy: {dup}")
        daemon_src = (GHCD / "GHC" / "Driver" / "Daemon.hs").read_text(
            encoding="utf-8")
        for name in ("classifyDaemonArgs", "ghcdVersion", "ghcdHealth",
                     "daemonUsage", "mcpProtocolVersion", "seedsOf"):
            self.assertIn(name, daemon_src)

    def test_regression_legacy_shapes_folded(self) -> None:
        for name in ("daemon-lsp", "daemon-dap", "daemon-mcp-bare",
                     "daemon-version", "daemon-health", "daemon-self-check",
                     "unified-lsp", "unified-dap", "unified-mcp-seed",
                     "unified-version", "unified-health", "unified-self-check",
                     "unified-compiler-passthrough"):
            self.assertIn(f"[PASS] {name}", self.output)

    # -- positive (+) leg ------------------------------------------------
    def test_positive_shapes_classify(self) -> None:
        for name in ("seeds-order", "seedsOf-pair", "version-identity",
                     "usage-identity", "version-bytes", "health-bytes",
                     "usage-bytes", "mcp-protocol", "compiler-argv-intact",
                     "compiler-empty"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_cabal_wires_daemon(self) -> None:
        cabal = (GHCD / "ghcd.cabal").read_text(encoding="utf-8")
        self.assertIn("GHC.Driver.Daemon", cabal)

    # -- negative (-) leg -------------------------------------------------
    def test_negative_shapes_refuse_closed(self) -> None:
        for name in ("refuse-unknown", "refuse-combined",
                     "refuse-positional", "refuse-bare-seed",
                     "refuse-dangling-seed", "refuse-mcp-flag",
                     "refuse-mcp-positional", "refuse-probe-combo",
                     "refuse-probe-extra", "refuse-empty-flag",
                     "refuse-bare-daemon", "refuse-trailing-seed",
                     "refuse-dap-seed", "refuse-carries-usage",
                     "unified-daemon-token-is-compiler"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_negative_no_spawn_in_dispatch_path(self) -> None:
        """The fold is structural: no process spawn or Python dependency
        in the dispatch code (comments excluded)."""
        for path in (GHCD / "GHC" / "Driver" / "Daemon.hs",
                     DRIVER / "UnifiedCli.hs",
                     GHCD / "GhcdMain.hs"):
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
