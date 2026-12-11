#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w285-s9a: primop/closure lowering + CP/stackmap bounds (triad).

Regression (pre-fix): slice-1 kernels with >255 local slots were refused
("local index out of range"); closure-tier quotWord#/remWord# rode signed
ldiv/lrem; closure methods failed the encoder walk ("bad stack at
return/ireturn") and HotSpot load (raw NUL in pool UTF8, iconst off-by-one).
Positive: 200-let wide-slot kernel prints 200; quotWord#(-1,7) via the RTS
Main launcher prints 2635249153387078802 (unsigned), both under -Xverify:all.
Negative: checkLocalSlot/checkFrameDelta refuse past 65535 (and negatives);
unsignedDivRemCall resolves only quot/remWord(64)#, never signed quotInt#.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w285-s9a", ROOT / ".build/w285-s9a/harness", ROOT / ".build/w285-s9a/obj"
OWNED = [ROOT / "native-hs/mstg/JvmClosureLower.hs", ROOT / "native-hs/mstg/JvmProductionLower.hs", ROOT / "native-hs/mstg/JvmPrimopLower.hs"]
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import qualified JvmClosureLower as C
import JvmProductionLower (lowerProductionModule, lowerProductionProgram, packageProductionLink, productionJar)
import qualified JvmPrimopLower as P
import MstgAst (MstgArg (..), MstgBind (..), MstgBinder (..), MstgExpr (..), MstgIdent (..), MstgItem (..), MstgLit (..), MstgModule (..), MstgOp (..), MstgRep (..), MstgRhs (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = do hPutStrLn stderr m; exitFailure
ident :: String -> MstgIdent; ident n = MstgIdent Nothing Nothing "v" n Nothing Nothing
wident :: String -> MstgIdent; wident n = MstgIdent (Just "main") (Just "W285w") "v" n Nothing Nothing
binder :: String -> MstgBinder; binder n = MstgBinder (ident n) [] Nothing
num :: String -> String -> MstgArg; num r v = MLitArg (NumberLit r v)
wideMod :: MstgModule; wideMod = MstgModule "w285" "Wide" "jvm" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind (binder "main") (MThunk (MLet False binds (MVar (ident "x199"))))]]
  where
    binds = [MstgBind (binder ("x" ++ show i)) (MThunk (expr i)) | i <- [0 :: Int .. 199]]
    expr 0 = MLit (NumberLit "int" "1")
    expr i = MOp (MPrimOp "+#") [MVarArg (ident ("x" ++ show (i - 1))), num "int" "1"] [] Nothing
wordMod :: MstgModule; wordMod = MstgModule "main" "W285w" "jvm" "3.0" [] [] [] [] [] [MBindGroup False [bind]]
  where
    argB = MstgBinder (wident "x") [MstgRep "int"] Nothing
    body = MOp (MPrimOp "quotWord#") [MVarArg (wident "x"), num "word" "7"] [] Nothing
    bind = MstgBind (MstgBinder (wident "f") [] Nothing) (MClosure "" "" [] [argB] body (Just [MstgRep "int"]) Nothing)
showRes :: Either String a -> String; showRes (Left e) = "LEFT " ++ e; showRes (Right _) = "RIGHT"
main :: IO (); main = getArgs >>= \\args -> case args of
  ["kernel-wide", out] -> case lowerProductionModule wideMod "main" >>= productionJar of
    Left e -> failWith e; Right jar -> BS.writeFile out jar >> putStrLn "KERNEL-OK"
  ["worddiv", out] -> case lowerProductionProgram [wordMod] "W285w.f" >>= \\link -> packageProductionLink link Nothing of
    Left e -> failWith e; Right jar -> BS.writeFile out jar >> putStrLn "WORDDIV-OK"
  ["limits"] -> mapM_ putStrLn [showRes (C.checkLocalSlot "t" 65535), showRes (C.checkLocalSlot "t" 65536), showRes (C.checkLocalSlot "t" (-1)), showRes (C.checkFrameDelta "t" 65536), show (map C.localSlotSize [3, 4, 255, 256]), show (P.unsignedDivRemCall "quotWord#"), show (P.unsignedDivRemCall "remWord64#"), show (P.unsignedDivRemCall "quotInt#"), show (P.isUnsignedDivRemOp "quotWord#")]
  _ -> failWith "usage"
"""
DIRS = ["native-hs/mstg", "native-hs/codegen", "native-hs/driver", "native-hs/jstg"]
PKGS = [x for p in "base bytestring containers directory filepath process unix".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return os.environ.get("PINNED_GHC") or shutil.which("ghc") or (hits[-1] if hits else "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java"))
    return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    for d in DIRS: assert (ROOT / d).is_dir(), f"missing compile closure dir {d}"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED) + (Path(__file__).read_bytes())).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    flags = ["-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wcompat"]
    proc = run([ghc, "--make", *flags, *PKGS, *[f"-i{ROOT / d}" for d in DIRS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=1200)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
def rts_cp(jdk: Path) -> str:
    jar = ROOT / ".build/jvm/ghc-jvm-rts.jar"
    if jar.is_file(): return str(jar)
    srcs = sorted(glob.glob(str(ROOT / "jvm/rts/src/ghcjvm/rts/*.java")))
    if not srcs: raise unittest.SkipTest("no RTS jar or jvm/rts sources for JVM execution leg")
    return str(cached_javac(srcs, extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(jdk / "javac")))
class PrimopBoundsTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w285-s9a-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
    def harness(self, *args: str):
        return run([str(self.bin), *args], self.work, timeout=300)
    def test_positive_wide_kernel_and_unsigned_quot(self) -> None:
        jar = self.work / "wide.jar"; jar2 = self.work / "wide2.jar"
        for out in (jar, jar2):
            p = self.harness("kernel-wide", str(out)); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn("KERNEL-OK", p.stdout)
        self.assertEqual(jar.read_bytes(), jar2.read_bytes(), "kernel jar not deterministic")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        rts = rts_cp(self.jdk)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{rts}:{jar}", "mstg.prod.Wide"], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "200"), out.stderr[-1000:])
        wjar = self.work / "word.jar"
        p = self.harness("worddiv", str(wjar)); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn("WORDDIV-OK", p.stdout)
        out = run([str(self.jdk / "java"), "-Xverify:all", "-cp", f"{rts}:{wjar}", "ghcjvm.rts.Main", str(wjar), "W285w.f", "-1"], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "2635249153387078802"), out.stderr[-1000:])
    def test_negative_bounds_fail_closed(self) -> None:
        p = self.harness("limits"); self.assertEqual(p.returncode, 0, p.stderr[-500:])
        lines = p.stdout.strip().splitlines(); self.assertEqual(len(lines), 9, p.stdout)
        self.assertEqual(lines[0], "RIGHT")
        for ln in lines[1:4]: self.assertTrue(ln.startswith("LEFT ") and "65535" in ln, ln)
        self.assertEqual(lines[4], "[1,2,2,4]")
        self.assertIn("divideUnsigned", lines[5]); self.assertIn("remainderUnsigned", lines[6])
        self.assertEqual(lines[7], "Nothing"); self.assertEqual(lines[8], "True")
if __name__ == "__main__":
    unittest.main()
