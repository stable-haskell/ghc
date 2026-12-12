#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 cpwide: closure-tier pool loads past index 255 (triad).

Regression (pre-fix): closure-tier CPushString/CLdcCondy/CFault and
pool-spilled CPushInt load through short ``ldc`` (u1 index), so any
module whose constant pool grows past 255 entries was refused with
"constant pool index overflow" before HotSpot ever saw it.
Fix: always emit ``ldc_w`` (u2 index, fixed 3-byte length matching
layout at every index); the u2 bound and the class-level
constant_pool_count bound still fail closed.
Positive (+): a module with 700 long-named filler binds (packed-info
chunks push string/condy/fault indices past 255) lowers, verifies
under -Xverify:all, and runs through ghcjvm.rts.Main; the same entry
with no fillers (small indices, still ldc_w) also runs.
Negative (-): a 22001-bind module exceeding the u2 method/pool
bounds is refused fail-closed and writes no jar.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import JvmProductionLower (lowerProductionProgram, packageProductionLink)
import MstgAst (MstgAlt (..), MstgAltCon (..), MstgAltType (..), MstgArg (..), MstgBind (..), MstgBinder (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgOp (..), MstgRep (..), MstgRhs (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
top :: String -> MstgIdent; top n = MstgIdent (Just "main") (Just "CpWide") "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent; loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
xId :: MstgIdent; xId = loc "x" 1
xArg :: MstgBinder; xArg = MstgBinder xId [MstgRep "int"] Nothing
num :: String -> MstgArg; num v = MLitArg (NumberLit "int" v)
filler :: String -> MstgBind
filler n = MstgBind (MstgBinder (top n) [] Nothing) (MClosure "reentrant" "dont-care" [] [xArg] (MOp (MPrimOp "+#") [MVarArg xId, num "1"] [MstgRep "int"] Nothing) (Just [MstgRep "int"]) Nothing)
entryBind :: MstgBind
entryBind = MstgBind (MstgBinder (top "f") [] Nothing) (MClosure "reentrant" "dont-care" [] [xArg] body (Just [MstgRep "int"]) Nothing)
  where
    body = MCase (MVar xId) (MstgBinder (loc "s" 7) [MstgRep "int"] Nothing) (MPrimAlt (MstgRep "int"))
      [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "11"))
      , MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MLit (NumberLit "int" "22")) ]
mkMod :: [MstgBind] -> MstgModule
mkMod bs = MstgModule "main" "CpWide" "jvm" "3.0" [] [] [] [] [] [MBindGroup False bs]
longName :: Int -> String; longName i = "filler" ++ show i ++ "_" ++ replicate 2000 'x'
shortName :: Int -> String; shortName i = "g" ++ show i
bigMod, smallMod, hugeMod :: MstgModule
bigMod = mkMod ([filler (longName i) | i <- [0 :: Int .. 699]] ++ [entryBind])
smallMod = mkMod [entryBind]
hugeMod = mkMod ([filler (shortName i) | i <- [0 :: Int .. 21999]] ++ [entryBind])
emit :: MstgModule -> FilePath -> IO ()
emit mm out = case lowerProductionProgram [mm] "CpWide.f" >>= \\link -> packageProductionLink link Nothing of
  Left e -> putStrLn ("LEFT " ++ e)
  Right jar -> BS.writeFile out jar >> putStrLn "OK"
main :: IO (); main = getArgs >>= \\args -> case args of
  ["big", out] -> emit bigMod out
  ["small", out] -> emit smallMod out
  ["huge", out] -> emit hugeMod out
  _ -> failWith "usage"
"""
DIRS = ["native-hs/mstg", "native-hs/codegen", "native-hs/driver", "native-hs/jstg"]

def run(cmd, cwd, *, guest=False, timeout=300):
    if guest:
        if sys.platform != "darwin":
            raise unittest.SkipTest("requires the macOS guest sandbox")
        policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                  f'(allow file-write* (subpath "{cwd}") (literal "/dev/null"))'
                  '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=cwd, timeout=timeout)


def guest_cp_count(jar: Path) -> int:
    with zipfile.ZipFile(jar) as zf:
        classes = [(info.file_size, zf.read(info.filename)) for info in zf.infolist() if info.filename.endswith(".class")]
    data = max(classes)[1]
    assert data[:4] == b"\xca\xfe\xba\xbe", "guest class magic"
    return int.from_bytes(data[8:10], "big")
class CpWideTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        tmp = tempfile.TemporaryDirectory(prefix="g37-cpwide-")
        cls.addClassCleanup(tmp.cleanup)
        cls.work = Path(tmp.name).resolve()
        cls.bin = cls.work / "harness"
        if not RTS.is_file():
            raise unittest.SkipTest("build the production RTS first")
        shutil.copyfile(RTS, cls.work / "rts.jar")
        ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc")
        cls.java = shutil.which("java")
        if not ghc or not cls.java:
            raise unittest.SkipTest("requires GHC 9.14 and JDK 25")
        (cls.work / "Harness.hs").write_text(HARNESS)
        proc = run([ghc, "--make", "-O0", "-Wall", "-Werror",
                    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                    "-Wcompat", "-XTupleSections", "-XScopedTypeVariables",
                    *[f"-i{ROOT / d}" for d in DIRS],
                    "Harness.hs", "-o", str(cls.bin)], cls.work, timeout=480)
        if proc.returncode:
            raise AssertionError(proc.stderr[-2000:])

    def emit(self, mode, jar):
        return run([str(self.bin), mode, str(jar)], self.work, guest=True)

    def run_entry(self, jar, arg):
        out = run([self.java, "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
                   "-XX:-UsePerfData", "-cp", f"rts.jar:{jar}", "ghcjvm.rts.Main",
                   str(jar), "CpWide.f", arg], self.work, guest=True, timeout=90)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        return out.stdout.strip()

    def test_regression_big_module_crosses_255(self):
        jar = self.work / "big.jar"
        p = self.emit("big", jar)
        self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertEqual(p.stdout.strip(), "OK")
        self.assertGreater(guest_cp_count(jar), 255)
        self.assertEqual(self.run_entry(jar, "1"), "22")
        self.assertEqual(self.run_entry(jar, "0"), "11")
    def test_positive_small_module_still_runs(self) -> None:
        jar = self.work / "small.jar"
        p = self.emit("small", jar)
        self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertEqual(p.stdout.strip(), "OK")
        self.assertEqual(self.run_entry(jar, "1"), "22")
    def test_negative_oversized_module_fails_closed(self) -> None:
        jar = self.work / "huge.jar"
        p = self.emit("huge", jar)
        self.assertEqual(p.returncode, 0, p.stderr[-1000:])
        self.assertTrue(p.stdout.strip().startswith("LEFT "), p.stdout)
        self.assertIn("method count", p.stdout)
        self.assertFalse(jar.exists(), "refused module must not write a jar")
if __name__ == "__main__":
    unittest.main()
