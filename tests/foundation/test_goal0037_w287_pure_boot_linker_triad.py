#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w287-g04 triad (PureJvmBootLinker/CasBoot207/JvmBootArchiveLower): regression = Lib.nope refused despite satisfied imports; positive = corpus/link/jar SHA-256 epochs stable and jar epoch equals hashlib oracle under HotSpot -Xverify:all; negative = malformed/mismatched/empty epochs fail closed."""
from __future__ import annotations
import glob, hashlib, shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "w287g04"
BIN, OBJ = BUILD / "harness", BUILD / "obj"
SRC = [ROOT / f"native-hs/mstg/{n}.hs" for n in ("PureJvmBootLinker", "CasBoot207", "JvmBootArchiveLower")] + [Path(__file__)]
DIRS = "mstg clr codegen declscc frontend-tools ghcd jstg llvm native-cli plan wasmgc driver".split()  # mstg first: its PureJvmBootLinker wins
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
DRIVER = r'''
module Main (main) where
import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import System.Environment (getArgs)
import MstgAst (MstgArg(..), MstgBind(..), MstgBinder(..), MstgExpr(..), MstgIdent(..), MstgItem(..), MstgLit(..), MstgModule(..), MstgOp(..), MstgRep(..), MstgRhs(..))
import InTreeMstgPipeline (CompiledModule(..))
import PureJvmBootLinker (bootLinkEpochHex, missingSymbolReason, nonClosedReason, parseLinkEpochHex, verifyBootLinkEpoch)
import qualified CasBoot207 as CB
import JvmBootArchiveLower (bcsClasses, bcsEpoch, compileBootArchiveToExecutableJar, compileBootArchiveToExecutableJarEpoch, jarEpochHex, verifyJarEpoch)
isL :: Either String a -> Bool
isL (Left _) = True; isL (Right _) = False
runChecks :: String -> [(String, Bool)] -> IO ()
runChecks tag checks = case [n | (n, ok) <- checks, not ok] of [] -> putStrLn tag; (bad : _) -> error bad
q :: String -> String -> String -> MstgIdent
q u m n = MstgIdent (Just u) (Just m) "v" n Nothing Nothing
mkMod :: String -> String -> [MstgBind] -> MstgModule
mkMod u n binds = MstgModule u n "jvm25" "3.0" [] [] [] [] [] [MBindGroup False binds]
libMod, kernel :: MstgModule
libMod = mkMod "u" "Lib" [MstgBind (MstgBinder (q "u" "Lib" "fib") [MstgRep "int"] Nothing) (MThunk (MLit (NumberLit "int" "42")))]
kernel = MstgModule "test" "KernelW287" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind entryB (MThunk body)]]
  where entryB = MstgBinder (MstgIdent (Just "test") (Just "KernelW287") "v" "main" Nothing Nothing) [MstgRep "int"] (Just True)
        body = MOp (MPrimOp "+#") [MLitArg (NumberLit "int" "40"), MLitArg (NumberLit "int" "2")] [MstgRep "int"] Nothing
mainFor :: MstgIdent -> CompiledModule
mainFor ref = CompiledModule "Main" (Just "h") [("Lib", "h")] mm mm
  where mm = mkMod "u" "Main" [MstgBind (MstgBinder (q "u" "Main" "entry") [MstgRep "int"] Nothing) (MThunk (MVar ref))]
lib :: CompiledModule
lib = CompiledModule "Lib" (Just "h") [] libMod libMod
fibRef, nopeRef, extRef :: MstgIdent
fibRef = q "u" "Lib" "fib"; nopeRef = q "u" "Lib" "nope"; extRef = q "u" "Data.List" "sort"
zeros :: String
zeros = replicate 64 '0'
casMain :: IO ()
casMain = runChecks ("CAS-OK " ++ ep) checks
  where entries = [("b.hs", CB.fnv1a64Hex "beta", CB.fnv1a64Hex "b2"), ("a.hs", CB.fnv1a64Hex "alpha", CB.fnv1a64Hex "a1")]
        ep = case CB.bootEpochDigest entries of Just e -> CB.epochHexText e; Nothing -> ""
        checks = [ ("digest-present", CB.bootEpochDigest entries /= Nothing), ("permutation-invariant", CB.bootEpochDigest (reverse entries) == CB.bootEpochDigest entries), ("verify-ok", maybe False (\e -> CB.verifyBootEpoch e entries == Right e) (CB.bootEpochDigest entries))
                 , ("mismatch-refused", ep /= zeros && isL (CB.verifyBootEpoch (CB.EpochHex zeros) entries)), ("empty-refused", CB.bootEpochDigest [] == Nothing), ("parse-short-refused", CB.parseEpochHex (replicate 16 'a') == Nothing)
                 , ("parse-upper-refused", CB.parseEpochHex (replicate 64 'A') == Nothing), ("parse-ok", fmap CB.epochHexText (CB.parseEpochHex ep) == Just ep && length ep == 64) ]
symsMain :: IO ()
symsMain = runChecks "SYMS-OK" checks
  where setFor ref = [lib, mainFor ref]
        ep = bootLinkEpochHex "entry" (setFor fibRef)
        checks = [ ("present-ok", missingSymbolReason (setFor fibRef) == Nothing), ("missing-refused", maybe False ("Lib.nope" `isInfixOf`) (missingSymbolReason (setFor nopeRef))), ("nonclosed-regression", nonClosedReason (setFor nopeRef) /= Nothing)
                 , ("external-ok", missingSymbolReason (setFor extRef) == Nothing), ("epoch-order-invariant", bootLinkEpochHex "entry" (reverse (setFor fibRef)) == ep), ("epoch-verify-ok", verifyBootLinkEpoch ep "entry" (setFor fibRef) == Right ep)
                 , ("epoch-mismatch-refused", ep /= zeros && isL (verifyBootLinkEpoch zeros "entry" (setFor fibRef))), ("epoch-malformed-refused", parseLinkEpochHex "XYZ" == Nothing && isL (verifyBootLinkEpoch "XYZ" "entry" (setFor fibRef))), ("epoch-empty-refused", isL (verifyBootLinkEpoch ep "entry" [])) ]
jarMain :: FilePath -> IO ()
jarMain path = case compileBootArchiveToExecutableJar [kernel] of
  Left err -> error err
  Right (jar, stats) -> do
    let ep = bcsEpoch stats
        epochOk = case compileBootArchiveToExecutableJarEpoch ep [kernel] of Right (jar2, _) -> jar2 == jar; Left _ -> False
        checks = [ ("epoch-is-jar-sha", ep == jarEpochHex jar && length ep == 64), ("verify-ok", verifyJarEpoch ep jar == Right ep), ("mismatch-refused", ep /= zeros && isL (verifyJarEpoch zeros jar))
                 , ("malformed-refused", isL (verifyJarEpoch "BAD!" jar)), ("epoch-compile-ok", epochOk), ("epoch-compile-refused", ep == zeros || isL (compileBootArchiveToExecutableJarEpoch zeros [kernel])) ]
    runChecks ("JAR-OK classes=" ++ show (bcsClasses stats) ++ " epoch=" ++ ep) checks
    BS.writeFile path jar
main :: IO ()
main = getArgs >>= \args -> case args of ("cas" : _) -> casMain; ("syms" : _) -> symsMain; ("jar" : path : _) -> jarMain path; _ -> error "usage"
'''
PROBE = r'''
import java.io.*; import java.net.*; import java.util.*; import java.util.jar.*;
public class Probe { public static void main(String[] a) throws Exception { JarFile jar = new JarFile(a[0]); int ok = 0;
  URLClassLoader cl = new URLClassLoader(new URL[]{new File(a[0]).toURI().toURL()}); Enumeration<JarEntry> es = jar.entries();
  while (es.hasMoreElements()) { String n = es.nextElement().getName(); if (n.endsWith(".class")) { Class.forName(n.substring(0, n.length()-6).replace('/', '.'), false, cl); ok++; } }
  System.out.println("PROBE ok=" + ok); } }
'''
def run(cmd, timeout=600): return subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return hits[-1] if hits else (shutil.which("ghc") or "")
ICONV_LS = [str(p) for p in sorted(Path("/nix/store").glob("*libiconv*/lib")) if (p / "libiconv.dylib").is_file()]
def find_java() -> str:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return str(hits[-1]) if hits else (shutil.which("java") or "")
class PureBootLinkerTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert pinned_ghc(), "pinned GHC 9.14 not found"
        BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
        stamp = hashlib.sha256(DRIVER.encode()).hexdigest()
        fresh = BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in SRC)
        if not fresh:
            src = BUILD / "Harness.hs"; src.write_text(DRIVER, encoding="utf-8")
            proc = run([pinned_ghc(), "--make", "-j2", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, *(["-L" + ICONV_LS[0]] if ICONV_LS else []), *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], f"-i{ROOT / 'frontend/src'}", "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=2700)
            assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
            (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8")
        cls.jar = BUILD / "Boot.jar"; cls.cas = run([str(BIN), "cas"]); cls.syms = run([str(BIN), "syms"]); cls.jarout = run([str(BIN), "jar", str(cls.jar)])
    def test_positive_epochs_match_independent_sha256(self) -> None:
        self.assertEqual((self.cas.returncode, self.jarout.returncode), (0, 0), self.cas.stderr[-1500:] + self.jarout.stderr[-1500:])
        cas_epoch = self.cas.stdout.strip().split()[-1]; jar_epoch = self.jarout.stdout.strip().split("epoch=")[-1].strip()
        self.assertEqual(len(cas_epoch), 64); self.assertEqual(jar_epoch, hashlib.sha256(self.jar.read_bytes()).hexdigest()); self.assertNotEqual(cas_epoch, jar_epoch)
    def test_positive_hotspot_verify_all_loads_epoch_jar(self) -> None:
        java = find_java(); self.assertTrue(java, "temurin java not found")
        classes = int(self.jarout.stdout.split("classes=")[-1].split()[0])
        probe_src = BUILD / "Probe.java"; probe_src.write_text(PROBE, encoding="utf-8")
        probe_dir = cached_javac([probe_src], javac_bin=java.replace("/java", "/javac"))
        probe = run([java, "-Xverify:all", "-cp", str(probe_dir), "Probe", str(self.jar)], timeout=300)
        self.assertEqual(probe.returncode, 0, probe.stderr[-1500:]); self.assertIn(f"PROBE ok={classes + 1}", probe.stdout)
    def test_regression_missing_symbol_refused_despite_satisfied_imports(self) -> None:
        self.assertEqual(self.syms.returncode, 0, self.syms.stderr[-1500:]); self.assertIn("SYMS-OK", self.syms.stdout)
    def test_negative_malformed_mismatch_empty_epochs_fail_closed(self) -> None:
        self.assertEqual((self.cas.returncode, self.syms.returncode, self.jarout.returncode), (0, 0, 0))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
