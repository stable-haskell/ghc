# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B19 (unified:driver-jar-assembly-admission).

Regression: ``mkJarSuccess`` admitted receipt evidence for archives that cannot
exist (empty/NUL output path, sub-22-byte JAR, negative JSTG bytes, empty or
NUL argv, repeated ``--program``). Pre-fix the probe fails to build
(``checkAssemblyAdmission`` undefined); post-fix ``SourceToJar`` refuses them
fail-closed (see Note [JarSuccess assembly admission]).

Positive (+): real-shaped evidence, boot-archive extra ``--program``, minimum
22-byte archive, determinism.

Negative (-): each corrupt input above refuses with a stable message.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)
STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

HARNESS_MAIN = r"""
module Main (main) where

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import SourceToJar

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

cc, ac :: [String]
cc = ["/bin/java", "compile"]
ac = ["/bin/java", "--program", "p.jar", "--out", "o.jar"]

adm :: FilePath -> Integer -> Int -> [String] -> [String] -> Either String ()
adm = checkAssemblyAdmission

mk :: FilePath -> Integer -> Int -> [String] -> [String] -> Bool
mk o b j c a = either (const False) (const True)
  (mkJarSuccess o b j c a Nothing Nothing Nothing Nothing Nothing Nothing Nothing)

main :: IO ()
main = do
  p1 <- check "admit-real-shape" (adm "o.jar" 4096 10 cc ac == Right ())
  p2 <- check "admit-minimum-archive" (adm "o.jar" 22 0 cc ac == Right ())
  p3 <- check "admit-boot-extra-program"
    (adm "o.jar" 100 1 cc (ac ++ ["--program", "boot.jar"]) == Right ())
  p4 <- check "admit-deterministic" (adm "o.jar" 100 1 cc ac == adm "o.jar" 100 1 cc ac)
  p5 <- check "mkJarSuccess-legacy-accepts" (mk "o.jar" 100 1 cc ac)
  n1 <- check "refuse-empty-output" (adm "" 100 1 cc ac == Left "jar output path is empty")
  n2 <- check "refuse-nul-output"
    (adm "o\NUL.jar" 100 1 cc ac == Left "jar output path contains NUL")
  n3 <- check "refuse-tiny-archive"
    (adm "o.jar" 21 1 cc ac == Left "jar byte count is below the 22-byte empty-archive minimum"
       && adm "o.jar" (-1) 1 cc ac /= Right ())
  n4 <- check "refuse-negative-jstg" (adm "o.jar" 100 (-1) cc ac == Left "jstg byte count is negative")
  n5 <- check "refuse-empty-compile-argv" (adm "o.jar" 100 1 [] ac == Left "compile argv is empty")
  n6 <- check "refuse-nul-assembly-argv"
    (adm "o.jar" 100 1 cc ["/bin/java", "a\NULb"] == Left "assembly argv contains NUL")
  n7 <- check "refuse-duplicate-program"
    (adm "o.jar" 100 1 cc (ac ++ ["--program", "p.jar"])
       == Left "assembly argv names the same --program jar twice")
  n8 <- check "mkJarSuccess-refuses-corrupt"
    (not (mk "" 100 1 cc ac) && not (mk "o.jar" 3 1 cc ac) && not (mk "o.jar" 100 1 cc []))
  let oks = [p1, p2, p3, p4, p5, n1, n2, n3, n4, n5, n6, n7, n8]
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


class UnifiedW179DriverB19TriadTests(unittest.TestCase):
    output: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w179-b19-"))
        (cls.tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
        outdir = cls.tmp / "obj"
        outdir.mkdir()
        probe = cls.tmp / "probe"
        build = _run([cls.ghc, "--make", "-j4", *STRICT_FLAGS,
                      "-hide-all-packages",
                      "-package", "base", "-package", "containers",
                      "-package", "directory", "-package", "filepath",
                      "-package", "unix", "-package", "bytestring",
                      "-package", "text",
                      "-inative-hs/native-cli", "-inative-hs/driver",
                      "-inative-hs/frontend-tools", "-inative-hs/jstg",
                      "-inative-hs/plan", "-inative-hs/ghcd",
                      str(cls.tmp / "Main.hs"),
                      "-outputdir", str(outdir), "-o", str(probe)], 580)
        if build.returncode != 0:
            raise AssertionError("B19 probe build failed:\n"
                                 + build.stderr.decode("utf-8", "replace")[-4000:])
        proc = _run([str(probe)], 120)
        cls.output = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError("B19 probe failed:\n" + cls.output[-4000:]
                                 + proc.stderr.decode("utf-8", "replace")[-2000:])

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _passes(self, names: tuple[str, ...]) -> None:
        for name in names:
            self.assertIn(f"[PASS] {name}", self.output)

    # -- regression ------------------------------------------------------
    def test_regression_probe_green(self) -> None:
        self.assertRegex(self.output, r"(?m)^assertions: 13$")
        self.assertRegex(self.output, r"(?m)^failures: 0$")

    # -- positive (+) ----------------------------------------------------
    def test_positive_admission(self) -> None:
        self._passes(("admit-real-shape", "admit-minimum-archive",
                      "admit-boot-extra-program", "admit-deterministic",
                      "mkJarSuccess-legacy-accepts"))

    def test_positive_note_defined_once(self) -> None:
        src = SRC.read_text(encoding="utf-8")
        self.assertEqual(len(re.findall(
            r"^-- Note \[JarSuccess assembly admission\]", src, re.M)), 1)
        self.assertIn("(see Note [JarSuccess assembly admission])", src)

    # -- negative (-) ----------------------------------------------------
    def test_negative_refuses_closed(self) -> None:
        self._passes(("refuse-empty-output", "refuse-nul-output",
                      "refuse-tiny-archive", "refuse-negative-jstg",
                      "refuse-empty-compile-argv", "refuse-nul-assembly-argv",
                      "refuse-duplicate-program", "mkJarSuccess-refuses-corrupt"))


if __name__ == "__main__":
    unittest.main()
