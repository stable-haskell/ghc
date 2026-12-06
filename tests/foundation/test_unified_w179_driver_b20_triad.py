# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-004/007 triad for Goal 0037 Phase B20 (unified:driver-partial-elimination).

Regression: nine ``native-hs/driver`` modules called partial Prelude functions
(``last``, ``init``, ``foldr1``, ``read``, ``!!``, ``Text.head``) whose failure
mode is an uncaught exception on malformed input. Pre-fix the source scan finds
them; post-fix the modules are total (see Note [B20 Partial Function
Elimination]) and compile clean under the strict warning set.

Positive (+): behavior of the rewritten total forms is unchanged on valid
inputs (``stagingDirFor``, ``completeContext``, ``parseVersion``) and every
touched module type-checks under ``-Wall -Werror -Wcompat ...``.

Negative (-): the scanner itself refuses injected partial calls (so the guard
cannot silently go blind), and the total forms stay total on edge inputs.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)
STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
AUDITED = [
    "SourceToJar", "DriverSlice", "CliHelpAndCompletions", "BootArchiveReuse",
    "StackageCabalParser", "StackageTestRunner", "LinkMetadata",
    "MetadataPruneCompact", "MetadataPruneEnvelope",
]
PARTIAL = re.compile(
    r"(?<![\w'.])(?:last|init|foldr1|foldl1|fromJust)\s+[a-z(]"
    r"|(?<![\w'])read\s+[a-z(]|\s!!\s|\bText\.head\b")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def partial_hits(src: str) -> list[str]:
    return [m.group(0) for m in PARTIAL.finditer(strip_noise(src))]


HARNESS_MAIN = r"""
module Main (main) where

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import CliHelpAndCompletions (DriverKind (DriverJvm), completeContext)
import DriverSlice (stagingDirFor)
import StackageCabalParser (parseVersion)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

main :: IO ()
main = do
  p1 <- check "staging-relative" (stagingDirFor "out/Main.jar" "x" == "out/Main.jar.staging-x")
  p2 <- check "staging-bare" (stagingDirFor "Main.jar" "x" == "./Main.jar.staging-x")
  p3 <- check "staging-root" (stagingDirFor "/Main.jar" "x" == "/Main.jar.staging-x")
  p4 <- check "complete-x-languages" (not (null (completeContext DriverJvm ["-x"] "")))
  p5 <- check "complete-shells" ("bash" `elem` completeContext DriverJvm ["--completions"] "b")
  p6 <- check "version-parse" (parseVersion "1.22.3" == [1, 22, 3])
  n1 <- check "complete-empty-prevs-total" (length (completeContext DriverJvm [] "--") >= 0)
  n2 <- check "staging-empty-total" (length (stagingDirFor "" "x") > 0)
  n3 <- check "version-garbage-total" (parseVersion "a.b" == [0, 0] && parseVersion "" == [0])
  let oks = [p1, p2, p3, p4, p5, p6, n1, n2, n3]
      bad = length (filter not oks)
  putStrLn ("assertions: " ++ show (length oks))
  putStrLn ("failures: " ++ show bad)
  if bad == 0 then return () else exitFailure
"""


def _find_ghc() -> str:
    import os
    for cand in (os.environ.get("PINNED_GHC"), PINNED_DEFAULT, "ghc"):
        if cand and shutil.which(cand):
            return cand
    raise unittest.SkipTest("pinned GHC 9.14 not found")


def _run(args: list[str], timeout: int) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(args, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout, check=False, cwd=str(ROOT))


PKGS = ["-hide-all-packages"] + [
    a for p in ("base", "containers", "directory", "filepath", "unix",
                "bytestring", "text", "process", "time", "array")
    for a in ("-package", p)]
INCS = ["-inative-hs/native-cli", "-inative-hs/driver",
        "-inative-hs/frontend-tools", "-inative-hs/jstg",
        "-inative-hs/plan", "-inative-hs/ghcd"]


class UnifiedW179DriverB20TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w179-b20-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", *STRICT_FLAGS, *PKGS, *INCS,
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 580)
        if build.returncode != 0:
            raise AssertionError("B20 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B20 probe failed:\n" + cls.output[-4000:]
                                 + proc.stderr.decode("utf-8", "replace")[-2000:])

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression ------------------------------------------------------
    def test_regression_no_partial_calls(self) -> None:
        for mod in AUDITED:
            src = (DRIVER / f"{mod}.hs").read_text(encoding="utf-8")
            self.assertEqual(partial_hits(src), [], mod)

    def test_regression_probe_green(self) -> None:
        self.assertRegex(self.output, r"(?m)^assertions: 9$")
        self.assertRegex(self.output, r"(?m)^failures: 0$")

    # -- positive (+) ----------------------------------------------------
    def test_positive_behavior_unchanged(self) -> None:
        for name in ("staging-relative", "staging-bare", "staging-root",
                     "complete-x-languages", "complete-shells", "version-parse"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_modules_strict_clean(self) -> None:
        mods = [str(DRIVER / f"{m}.hs") for m in AUDITED]
        proc = _run([self.ghc, "-fno-code", *STRICT_FLAGS, *PKGS, *INCS,
                     "-outputdir", str(self.tmp / "chk"), *mods], 580)
        self.assertEqual(proc.returncode, 0,
                         proc.stderr.decode("utf-8", "replace")[-4000:])

    def test_positive_note_defined_once(self) -> None:
        src = (DRIVER / "SourceToJar.hs").read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^\{- Note \[B20 Partial Function Elimination\]", src, re.M)), 1)

    # -- negative (-) ----------------------------------------------------
    def test_negative_scanner_detects_injected_partials(self) -> None:
        for bad in ("f xs = last xs", "g xs = init xs", "h xs = foldr1 (+) xs",
                    "k s = read s", "m xs = xs !! 3", "t x = Text.head x"):
            self.assertTrue(partial_hits(bad + "\n"), bad)
        for ok in ('s = "last word"', "-- last x", "{- init x -}\nz = 1"):
            self.assertEqual(partial_hits(ok + "\n"), [], ok)

    def test_negative_total_on_edges(self) -> None:
        for name in ("complete-empty-prevs-total", "staging-empty-total",
                     "version-garbage-total"):
            self.assertIn(f"[PASS] {name}", self.output)


if __name__ == "__main__":
    unittest.main()
