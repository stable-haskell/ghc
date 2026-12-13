#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for resolved JVM artifact discovery in the CAS epoch (casepoch240).

Regression: the automatic .pkg-cas doors fingerprinted only the
compiler executable plus an optional conventional RTS jar
(discoverRtsJar), so mutating the consumed installed RTS tree
(e.g. Linker.class under libexec/ghc-jvm/rts-classes, or the
GHC_JVM_RTS_CLASSES override) left every key unchanged and stale
entries reachable. discoverJvmArtifacts now resolves the whole
consumed set (RTS tree by sorted relative path, boot archive,
bcprov, validator when present, existing jar) and both pipelines
bind it. Pre-fix the probe cannot import discoverJvmArtifacts
and keys ignore tree mutations. Positive (+): deterministic,
sorted, override-resolved. Negative (-): configured missing /
wrong-kind RTS dir, missing boot jar, and a symlinked tree entry
(cycle vector) refuse. Standalone probe build only.
"""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE_HS = """module Main (main) where
import qualified Data.ByteString as B
import Data.List (intercalate)
import PkgCasFormat (utf8Encode)
import PkgCasHash (toHexLower)
import PkgCasWriter (casSourceKey, discoverJvmArtifacts, liveCasFingerprint, mkCasFingerprint)
import System.Environment (getArgs, setEnv, unsetEnv)
import System.FilePath (isAbsolute)
main :: IO ()
main = do
  args <- getArgs
  case args of
    [exe, mut, ovr, linkTree, devExe] -> run exe mut ovr linkTree devExe
    _ -> putStrLn "USAGE"
run :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> IO ()
run exe mut ovr linkTree devExe = do
  mapM_ unsetEnv ["GHC_JVM_RTS_CLASSES", "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_BCPROV_JAR", "GHC_JVM_VALIDATOR_JAR"]
  rows1 <- discoverJvmArtifacts exe; printRows "INSTALLED" rows1
  k1 <- keyFor exe rows1; putStrLn ("KEY1 " ++ k1)
  rows1b <- discoverJvmArtifacts exe; k1b <- keyFor exe rows1b; putStrLn ("KEY1AGAIN " ++ k1b)
  B.writeFile mut (utf8Encode "linker-v2-mutated")
  rows2 <- discoverJvmArtifacts exe; k2 <- keyFor exe rows2; putStrLn ("KEY2MUT " ++ k2)
  setEnv "GHC_JVM_RTS_CLASSES" ovr
  rows3 <- discoverJvmArtifacts exe; printRows "OVERRIDE" rows3
  k3 <- keyFor exe rows3; putStrLn ("KEY3OVR " ++ k3)
  setEnv "GHC_JVM_RTS_CLASSES" "definitely-missing-rts-dir"
  neg1 <- discoverJvmArtifacts exe; putStrLn ("NEGMISSING " ++ either id (const "OKBAD") neg1)
  setEnv "GHC_JVM_RTS_CLASSES" mut
  neg2 <- discoverJvmArtifacts exe; putStrLn ("NEGFILE " ++ either id (const "OKBAD") neg2)
  setEnv "GHC_JVM_RTS_CLASSES" linkTree
  neg3 <- discoverJvmArtifacts exe; putStrLn ("NEGLINK " ++ either id (const "OKBAD") neg3)
  unsetEnv "GHC_JVM_RTS_CLASSES"; setEnv "GHC_JVM_PRODUCTION_BOOT_JAR" "missing-boot.jar"
  neg4 <- discoverJvmArtifacts exe; putStrLn ("NEGBOOT " ++ either id (const "OKBAD") neg4)
  unsetEnv "GHC_JVM_PRODUCTION_BOOT_JAR"
  devRows <- discoverJvmArtifacts devExe
  putStrLn ("DEVROWS " ++ either (\\e -> "LEFT " ++ e) (show . map fst) devRows)
keyFor :: FilePath -> Either String [(String, FilePath)] -> IO String
keyFor exe rowsE = case rowsE of
  Left e -> pure ("LEFT " ++ e)
  Right rows -> do
    fpE <- liveCasFingerprint (mkCasFingerprint "compiler-x" "rts-x" "codegen-x") (("compiler/executable", exe) : rows)
    pure (either ("LEFT " ++) (\\fp -> toHexLower (casSourceKey fp "Main" (utf8Encode "src") [])) fpE)
printRows :: String -> Either String [(String, FilePath)] -> IO ()
printRows tag rowsE = case rowsE of
  Left e -> putStrLn (tag ++ "LEFT " ++ e)
  Right rows -> do
    putStrLn (tag ++ " " ++ intercalate "," (map fst rows))
    putStrLn (tag ++ "PATHS " ++ intercalate "," (map snd rows))
    putStrLn (tag ++ "ABS " ++ if all isAbsolute (map snd rows) then "OK" else "BAD")
"""
ENV4 = ["GHC_JVM_RTS_CLASSES", "GHC_JVM_PRODUCTION_BOOT_JAR", "GHC_JVM_BCPROV_JAR", "GHC_JVM_VALIDATOR_JAR"]
class Casepoch240TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc: raise unittest.SkipTest("no standalone ghc (set GHC_JVM_STANDALONE_GHC)")
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-casepoch240-"); cls.addClassCleanup(cls.tmp.cleanup)
        work = Path(cls.tmp.name); root = work / "prefix" / "libexec" / "ghc-jvm"; rts = root / "rts-classes" / "ghcjvm" / "rts"
        def w(p, s):
            p.parent.mkdir(parents=True, exist_ok=True); p.write_text(s, encoding="utf-8")
        w(work / "prefix/bin/ghc", "exe-v1\n"); w(work / "prefix/bin/ghc-jvm-rts.jar", "rts-jar-v1\n")
        w(root / "boot.jar", "boot-v1\n"); w(root / "deps/bcprov-jdk18on-1.83.jar", "bcprov-v1\n")
        w(root / "jvm/ghc-jvm-validator.jar", "validator-v1\n")
        w(rts / "JarMain.class", "jarmain-v1\n"); w(rts / "Linker.class", "linker-v1\n"); w(rts / "Loader.class", "loader-v1\n")
        ovr = work / "override/ghcjvm/rts"; w(ovr / "JarMain.class", "jarmain-ovr\n"); w(ovr / "Linker.class", "linker-ovr\n")
        link = work / "linktree/ghcjvm/rts"; w(link / "JarMain.class", "jarmain-link\n"); os.symlink("JarMain.class", link / "Evil.class")
        w(work / "devbin/ghc", "dev-exe\n")
        (work / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        cmd = [ghc, "--make", "-outputdir", ".", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wmissing-export-lists", "-Wno-name-shadowing", "-cpp", f"-i{ROOT}/native-hs/mstg", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "unix", "Probe.hs", "-o", "probe"]
        if sys.platform.startswith("linux"): cmd += ["-lcrypto"]
        res = subprocess.run(cmd, cwd=work, timeout=600, capture_output=True, env={k: v for k, v in os.environ.items() if k not in ENV4})
        if res.returncode != 0: raise AssertionError("probe build refused:\n" + res.stderr.decode("utf-8", "replace"))
        out = subprocess.run([str(work / "probe"), "prefix/bin/ghc", "prefix/libexec/ghc-jvm/rts-classes/ghcjvm/rts/Linker.class", "override", "linktree", "devbin/ghc"], cwd=work, timeout=60, capture_output=True, text=True, env={k: v for k, v in os.environ.items() if k not in ENV4})
        assert out.returncode == 0, f"probe crashed:\n{out.stdout}\n{out.stderr}"
        cls.work = work; cls.vals = dict(line.split(" ", 1) for line in out.stdout.splitlines() if " " in line)
    def test_regression_installed_tree_mutation_drifts_key(self):
        v = self.vals  # mutating only Linker.class inside the installed RTS tree
        self.assertTrue(re.fullmatch(r"[0-9a-f]{64}", v["KEY1"]), v["KEY1"])
        self.assertNotEqual(v["KEY2MUT"], v["KEY1"])  # pre-fix jar-only probing left this equal
        src = (ROOT / "native-hs/mstg/PkgCasWriter.hs").read_text(encoding="utf-8")
        self.assertIn("discoverJvmArtifacts :: FilePath -> IO (Either String [(String, FilePath)])", src)
        for name in ("UnifiedInTreePipeline.hs", "InTreeMstgPipeline.hs"):
            pipe = (ROOT / "native-hs/mstg" / name).read_text(encoding="utf-8")
            self.assertIn("discoverJvmArtifacts exe", pipe); self.assertNotIn("discoverRtsJar exe", pipe)
    def test_regression_installed_layout_rows_complete_sorted_absolute(self):
        v = self.vals; names = v["INSTALLED"].split(",")
        self.assertEqual(set(names), {"rts/ghcjvm/rts/JarMain.class", "rts/ghcjvm/rts/Linker.class", "rts/ghcjvm/rts/Loader.class", "rts/boot-archive", "rts/bcprov-archive", "rts/validator-archive", "rts/ghc-jvm-rts.jar"})
        self.assertFalse(any(n.startswith("compiler/") for n in names))  # compiler excluded
        tree = [n for n in names if n.startswith("rts/ghcjvm/")]; self.assertEqual(tree, sorted(tree))
        self.assertEqual(v["INSTALLEDABS"], "OK"); self.assertIn("rts-classes", v["INSTALLEDPATHS"])
    def test_positive_deterministic_and_override_resolved(self):
        v = self.vals
        self.assertEqual(v["KEY1"], v["KEY1AGAIN"])  # same resolved set, same key
        self.assertNotEqual(v["KEY3OVR"], v["KEY1"])
        self.assertIn(str((self.work / "override").resolve()), v["OVERRIDEPATHS"])  # override dir consumed
        self.assertIn("rts/ghcjvm/rts/Linker.class", v["OVERRIDE"].split(","))
        self.assertEqual(v["INSTALLEDABS"], "OK"); self.assertEqual(v["OVERRIDEABS"], "OK")
    def test_positive_dev_build_without_installed_root(self):
        self.assertEqual(self.vals["DEVROWS"], "[]")  # no root, no env: compiler-only keying as before
    def test_negative_configured_missing_and_wrong_kind_refused(self):
        v = self.vals
        for k in ("NEGMISSING", "NEGFILE", "NEGBOOT"):
            self.assertTrue(v[k].startswith("cas-refuse:"), f"{k}={v[k]!r}")
        self.assertIn("definitely-missing-rts-dir", v["NEGMISSING"]); self.assertIn("missing-boot.jar", v["NEGBOOT"])
    def test_negative_symlinked_tree_entry_refused(self):
        self.assertTrue(self.vals["NEGLINK"].startswith("cas-refuse:"), self.vals["NEGLINK"])
        self.assertIn("Evil.class", self.vals["NEGLINK"])
if __name__ == "__main__": unittest.main()
