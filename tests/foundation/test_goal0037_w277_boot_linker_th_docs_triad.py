#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w277-s8d): boot-linker / phase-pipe hardening triad.

Regression: duplicate user modules and empty-unit modules linked
silently before; duplicate topo keys kept the first by input order.
Positive: Lib+Main+BootA/BootB link to a runnable jar (177) and
reversed inputs give byte-identical jars. Negative: dup user,
missing unit, dup boot, checked-topo violations refuse, no jar.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
LINKER = ROOT / "native-hs/driver/PureJvmBootLinker.hs"
PIPE = ROOT / "native-hs/mstg/UnifiedMstgPhasePipe.hs"
BUILD, BIN, OBJ = ROOT / ".build/w277-s8d", ROOT / ".build/w277-s8d/harness", ROOT / ".build/w277-s8d/obj"
LIB = "module Lib where\nimport Data.List (foldl')\n{-# NOINLINE fib #-}\nfib :: Int -> Int\nfib 0 = 0\nfib 1 = 1\nfib n = fib (n - 1) + fib (n - 2)\n{-# NOINLINE total #-}\ntotal :: [Int] -> Int\ntotal xs = foldl' (+) 0 xs\n"
BOOTA = "{-# LANGUAGE MagicHash #-}\nmodule BootA where\nimport GHC.Exts\n{-# NOINLINE probeA #-}\nprobeA :: Int# -> Int# -> Int#\nprobeA x y = x +# y\n"
BOOTB = "{-# LANGUAGE MagicHash #-}\nmodule BootB where\nimport GHC.Exts\nimport BootA (probeA)\n{-# NOINLINE probeB #-}\nprobeB :: Int# -> Int# -> Int#\nprobeB x y = probeA x y +# 1#\n"
MAIN = ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport Lib (fib, total)\nimport BootB (probeB)\n"
        "{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (probeB 100# 6#) + fib 10 + total [1, 2, 3, 4, 5]\nmain :: IO ()\nmain = print entry\n")
HARNESS = r"""module Main (main) where
import qualified Data.ByteString as BS
import MstgAst (MstgModule(..), MstgIdent(..), MstgBinder(..), MstgExpr(..), MstgRhs(..), MstgBind(..), MstgItem(..), localIdent)
import PureJvmBootLinker (GhcToolchain(..), checkDuplicateBootModules, checkDuplicateModules, checkModuleUnits, compileHsToMstg, defaultBootLinkSpec, linkWorkloadJar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (takeFileName)
import System.IO (hPutStrLn, stderr)
import UnifiedMstgPhasePipe (flattenTopoLayers, topoModules, topoModulesChecked)
failWith :: String -> IO a
failWith m = do hPutStrLn stderr m; exitFailure -- short
isL :: Either String a -> Bool
isL (Left _) = True; isL (Right _) = False
mk :: String -> String -> MstgModule
mk u n = MstgModule u n "jvm25" "3.0" [] [] [] [] [] []
refA :: MstgIdent
refA = MstgIdent (Just "u") (Just "A") "v" "f" Nothing Nothing
modB :: MstgModule
modB = (mk "u" "B") { mstgItems = [MBindGroup True [MstgBind (MstgBinder (localIdent "g" 1) [] Nothing) (MThunk (MVar refA))]] }
modA2 :: MstgModule
modA2 = (mk "u" "A") { mstgItems = [MStringItem (MstgBinder (localIdent "s" 1) [] Nothing) "x"] }
unitChecks :: [(String, Bool)]
unitChecks =
  [ ("nounit-refused", isL (checkModuleUnits [mk "" "A"]))
  , ("noname-refused", isL (checkModuleUnits [mk "u" ""]))
  , ("units-ok", not (isL (checkModuleUnits [mk "u" "A", modB])))
  , ("dupmod-refused", isL (checkDuplicateModules [mk "u" "A", mk "u" "A"]))
  , ("samename-diffunit-ok", not (isL (checkDuplicateModules [mk "u" "A", mk "v" "A"])))
  , ("boot-samename-refused", isL (checkDuplicateBootModules [mk "u" "B", mk "v" "B"]))
  , ("topocheck-dup-refused", isL (topoModulesChecked [mk "u" "A", mk "u" "A"]))
  , ("topocheck-nounit-refused", isL (topoModulesChecked [mk "" "A"]))
  , ("topocheck-depsfirst", flattenTopoLayers (either (const []) id (topoModulesChecked [modB, mk "u" "A"])) == [mk "u" "A", modB])
  , ("topo-permutation-invariant", flattenTopoLayers (topoModules [modA2, mk "u" "A"]) == flattenTopoLayers (topoModules [mk "u" "A", modA2]))
  ]
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["unit"] -> case [n | (n, ok) <- unitChecks, not ok] of
      [] -> putStrLn "unit-ok"
      (bad : _) -> failWith ("unit-check-failed: " ++ bad)
    (libdir : mode : tmpRoot : outJar : srcPaths) -> do
      contents <- mapM (\p -> do c <- readFile p; pure (takeFileName p, c)) srcPaths
      compiled <- compileHsToMstg (GhcToolchain libdir "-O1") tmpRoot contents
      case compiled of
        Left err -> failWith err
        Right pairs -> do
          let boot = [m | (n, m) <- pairs, n `elem` ["BootA", "BootB"]]
              user = [m | (n, m) <- pairs, n `notElem` ["BootA", "BootB"]]
              clear u = u { mstgUnit = "" }
              linked = case mode of
                "revboot" -> linkWorkloadJar (defaultBootLinkSpec "Main.entry") (reverse user) (reverse boot)
                "dupuser" -> linkWorkloadJar (defaultBootLinkSpec "Main.entry") (user ++ user) boot
                "nounit" -> linkWorkloadJar (defaultBootLinkSpec "Main.entry") (map clear user) boot
                "dupboot" -> linkWorkloadJar (defaultBootLinkSpec "Main.entry") user (boot ++ boot)
                _ -> linkWorkloadJar (defaultBootLinkSpec "Main.entry") user boot
          case linked of
            Left err -> failWith err
            Right (jar, _) -> BS.writeFile outJar jar
    _ -> failWith "usage"
"""
DIRS = "driver mstg clr codegen declscc frontend-tools ghcd jstg llvm native-cli plan wasmgc".split()  # driver first: its PureJvmBootLinker shadows the mstg namesake
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob(os.environ.get("PINNED_GHC", "/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")))
    return hits[-1] if hits else shutil.which("ghc") or ""
def build_harness() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(HARNESS.encode()).hexdigest()
    fresh = (BIN.is_file() and (BUILD / "harness.sha256").is_file()
             and (BUILD / "harness.sha256").read_text().strip() == stamp
             and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in (LINKER, PIPE, Path(__file__))))
    if not fresh:
        BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
        src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                    *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], f"-i{ROOT / 'frontend/src'}", "-main-is", "Main", str(src),
                    "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=1800)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8")
    return BIN, libdir
class BootLinkerHardeningTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w277-link-"); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_harness()
        cls.java = shutil.which("java") or ""; assert cls.java, "java not found"
        srcdir = cls.work / "src"; srcdir.mkdir()
        for name, text in (("Lib.hs", LIB), ("BootA.hs", BOOTA), ("BootB.hs", BOOTB), ("Main.hs", MAIN)): (srcdir / name).write_text(text, encoding="utf-8")
        cls.srcs = [str(srcdir / n) for n in ("Lib.hs", "BootA.hs", "BootB.hs", "Main.hs")]
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def link(self, tag: str, mode: str):
        out = self.work / f"{tag}.jar"; return run([str(self.bin), self.libdir, mode, str(self.work / f"mstg-{tag}"), str(out), *self.srcs], self.work, timeout=600), out
    def test_regression_dup_user_and_missing_unit_refused(self) -> None:
        for tag in ("dupuser", "nounit"):
            with self.subTest(case=tag):
                proc, jar = self.link(tag, tag)
                self.assertNotEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-1500:])
                self.assertFalse(jar.exists(), f"{tag}: jar written on refusal")
    def test_positive_deterministic_jar_runs(self) -> None:
        (self.work / "Probe.java").write_text("public class Probe { public static void main(String[] a) { System.out.println(\"jdk-ok\"); } }\n", encoding="utf-8")
        out = run([self.java, "-cp", str(cached_javac([self.work / "Probe.java"], cache_root=self.work / "javac-cache")), "Probe"], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "jdk-ok"), out.stderr[-1000:])
        proc1, jar1 = self.link("link", "link"); self.assertEqual(proc1.returncode, 0, (proc1.stdout + proc1.stderr)[-1500:])
        proc2, jar2 = self.link("revboot", "revboot"); self.assertEqual(proc2.returncode, 0, (proc2.stdout + proc2.stderr)[-1500:])
        self.assertEqual(jar1.read_bytes(), jar2.read_bytes(), "reversed inputs must link byte-identically")
        out = run([self.java, "-Xverify:all", "-jar", str(jar1)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "177"), out.stderr[-1000:])
    def test_negative_topo_and_dup_boot_refused(self) -> None:
        proc = run([str(self.bin), "unit"], self.work, timeout=120)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-1500:]); self.assertIn("unit-ok", proc.stdout)
        proc, jar = self.link("dupboot", "dupboot")
        self.assertNotEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-1500:]); self.assertFalse(jar.exists())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
