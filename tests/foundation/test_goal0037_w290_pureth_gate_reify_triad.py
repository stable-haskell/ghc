#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w290-g11: PureTH derive/reify determinism + impurity gate.
Regression (pre-fix): plain deriveJSON accepted duplicate/blank tags
that deriveJSONWith refused; makeClassy accepted empty/duplicate-field
records makeLenses refused; lookup names with inner blanks and checked
envs with duplicate definitions or blank names were accepted;
unsafePerformIO#/readFile# primop spellings evaded the gate while
qualified pure primops were refused. Positive (+): valid derivations,
sig+definition envs and deterministic fresh names pass. Negative (-):
blanks, duplicates and impure primop spellings fail closed.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w290-g11", ROOT / ".build/w290-g11/harness", ROOT / ".build/w290-g11/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("PureThDerive.hs", "PureThReify.hs", "PureThImpurityGate.hs")]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import PureThAst
import PureThDerive
import PureThImpurityGate
import PureThReify
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith m = do hPutStrLn stderr m; exitFailure
bang = Bang NoSourceUnpackedness NoSourceStrictness; tyInt = ConT (mkNameQ Nothing "Int")
fld x = (mkNameQ Nothing x, bang, tyInt)
recD t c fs = DataD [] (mkNameQ Nothing t) [] Nothing [RecC (mkNameQ Nothing c) fs] []
sumD t cs = DataD [] (mkNameQ Nothing t) [] Nothing cs []
defn x = FunD (mkNameQ Nothing x) [Clause [VarP (mkNameQ Nothing "x")] (NormalB (VarE (mkNameQ Nothing "x"))) []]
sig x = SigD (mkNameQ Nothing x) tyInt
dupTagEnv = envFromDecs [sumD "T" [NormalC (mkNameQ (Just "M1") "MkT") [], NormalC (mkNameQ (Just "M2") "MkT") []]]
okSumEnv = envFromDecs [sumD "Two" [NormalC (mkNameQ Nothing "A") [], NormalC (mkNameQ Nothing "B") []]]
blankConEnv = envFromDecs [sumD "Bc" [NormalC (mkNameQ Nothing " ") []]]
emptyRecEnv = envFromDecs [recD "E" "E" []]
dupFldEnv = envFromDecs [recD "R" "MkR" [fld "x", fld "x"]]
okRecEnv = envFromDecs [recD "Pt" "MkPt" [fld "px", fld "py"]]
showR r = case r of Left e -> "LEFT " ++ show e; Right ds -> "RIGHT " ++ show (length ds)
showEnv r = case r of Left e -> "LEFT " ++ show e; Right _ -> "RIGHT env"
gateOf e = case checkExp (3, 7) e of GateClean -> "CLEAN"; GateRefused ds -> "REFUSED " ++ show (length ds) ++ " " ++ show (map diagCategory ds)
traceOf ss = case checkEvalTrace (1, 1) ss of GateClean -> "CLEAN"; GateRefused ds -> "REFUSED " ++ show (map diagCategory ds)
main = getArgs >>= \args -> case args of
  ["derive"] -> mapM_ putStrLn [showR (deriveJSON dupTagEnv (mkNameQ Nothing "T")), showR (deriveJSONWith defaultJsonOptions dupTagEnv (mkNameQ Nothing "T")), showR (deriveJSON okSumEnv (mkNameQ Nothing "Two")), showR (deriveJSON blankConEnv (mkNameQ Nothing "Bc")), showR (deriveJSONWith defaultJsonOptions blankConEnv (mkNameQ Nothing "Bc"))]
  ["classy"] -> mapM_ putStrLn [showR (makeClassy emptyRecEnv 7 (mkNameQ Nothing "E")), showR (makeLenses emptyRecEnv 7 (mkNameQ Nothing "E")), showR (makeClassy dupFldEnv 7 (mkNameQ Nothing "R")), showR (makeClassy okRecEnv 7 (mkNameQ Nothing "Pt")), showR (makeLenses okRecEnv 7 (mkNameQ Nothing "Pt"))]
  ["lookup"] -> mapM_ putStrLn [showR (expandLookupTable 1 "bad name" [(1, 2)]), showR (expandLookupTable 1 "  " [(1, 2)]), showR (expandLookupTable 1 "lookupOp" [(1, 10), (2, 20)]), showR (expandLookupTable 1 "lookupOp" [(1, 10), (1, 20)])]
  ["reify"] -> mapM_ putStrLn [showEnv (envFromDecsChecked [defn "f", defn "f"]), showEnv (envFromDecsChecked [sig "f", defn "f"]), showEnv (envFromDecsChecked [sig "f", defn "f", defn "f"]), showEnv (envFromDecsChecked [sig "f", sig "f"]), showEnv (envFromDecsChecked [recD " " "Mk" []]), showEnv (envFromDecsChecked [sig "f", defn "f", sig "g", defn "g"])]
  ["fresh"] -> mapM_ putStrLn [show (newNameChecked 1 "a b" 1), show (newNameChecked 1 "" 1), show (newNameChecked 1 "ok" (-1)), show (newNameChecked 5 "ok" 2 == Right (newName 5 "ok" 2)), show (newNameChecked 5 "ok" 2 == newNameChecked 5 "ok" 2)]
  ["gate"] -> mapM_ putStrLn [gateOf (VarE (mkNameQ (Just "Prelude") "unsafePerformIO#")), gateOf (VarE (mkNameQ Nothing "realWorld#")), gateOf (VarE (mkNameQ (Just "Prelude") "readFile#")), gateOf (VarE (mkNameQ (Just "Prelude") "modifyIORef'")), gateOf (QuoteE QuoteExp "x = realWorld#"), gateOf (VarE (mkNameQ (Just "Foo") "bar"))]
  ["trace"] -> mapM_ putStrLn [traceOf ["GHC.Prim.plusInt64#", "maskInt"], traceOf ["Prelude.readFile#"], traceOf ["iserv"]]
  _ -> failWith "usage"
'''
PROBE = "public class Probe { public static void main(String[] a) { System.out.println(\"probe-ok\"); } }\n"
def run(cmd, cwd, timeout=300):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else "") or shutil.which("ghc") or ""
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def build_harness() -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return BIN
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    env = dict(os.environ); sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"
    if Path(sdk).is_dir(): env["LIBRARY_PATH"] = sdk + os.pathsep + env.get("LIBRARY_PATH", "")
    pkgs = [x for p in "base containers bytestring".split() for x in ("-package", p)]
    cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wcompat", *pkgs, f"-i{ROOT / 'native-hs/mstg'}", "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN
class PureThGateReifyTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290-g11-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
    def lines(self, mode: str) -> list[str]:
        p = run([str(self.bin), mode], self.work, timeout=120); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); return p.stdout.strip().splitlines()
    def test_regression_parity_and_primop_evasion(self) -> None:
        d = self.lines("derive"); self.assertIn('DuplicateJsonKey "MkT"', d[0]); self.assertEqual(d[0], d[1])  # pre-fix: plain deriveJSON said RIGHT
        c = self.lines("classy"); self.assertIn("NoFields", c[0]); self.assertIn("DuplicateField", c[2])  # pre-fix: vacuous Has class
        g = self.lines("gate"); self.assertEqual(g[0], "REFUSED 1 [CatUnsafePerform]")  # pre-fix: evaded by trailing #
        self.assertEqual(g[2], "REFUSED 1 [CatFileIO]")
        self.assertEqual(self.lines("trace")[0], "CLEAN")  # pre-fix: qualified pure primop refused
    def test_positive_valid_derivations_determinism_and_java_probe(self) -> None:
        self.assertEqual(self.lines("derive")[2], "RIGHT 2")
        c = self.lines("classy"); self.assertEqual((c[3], c[4]), ("RIGHT 2", "RIGHT 12"))
        self.assertEqual(self.lines("lookup")[2], "RIGHT 1")
        r = self.lines("reify"); self.assertEqual((r[1], r[5]), ("RIGHT env", "RIGHT env"))
        f = self.lines("fresh"); self.assertEqual((f[3], f[4]), ("True", "True"))
        self.assertEqual(self.lines("gate")[5], "CLEAN")
        src = self.work / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([src], javac_bin=str(self.jdk / "javac") if (self.jdk / "javac").is_file() else None)
        out = run([str(self.jdk / "java"), "-cp", str(cp), "Probe"], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "probe-ok"), out.stderr[-1000:])
    def test_negative_fail_closed_blanks_duplicates_impurities(self) -> None:
        d = self.lines("derive"); self.assertIn("blank constructor name", d[3]); self.assertIn("blank constructor name", d[4])
        lk = self.lines("lookup"); self.assertIn("BlankLookupName", lk[0]); self.assertIn("BlankLookupName", lk[1]); self.assertIn("DuplicateLookupKey", lk[3])
        r = self.lines("reify"); self.assertIn("DuplicateVar", r[0]); self.assertIn("DuplicateVar", r[2]); self.assertIn("DuplicateVar", r[3]); self.assertIn("BlankEntryName", r[4])
        f = self.lines("fresh"); self.assertIn("BlankFreshNameBase", f[0]); self.assertIn("BlankFreshNameBase", f[1]); self.assertIn("NegativeFreshCounter", f[2])
        g = self.lines("gate"); self.assertEqual(g[1], "REFUSED 1 [CatRunIO]"); self.assertEqual(g[3], "REFUSED 1 [CatRunIO]")
        self.assertTrue(g[4].startswith("REFUSED") and "CatRunIO" in g[4], g[4])
        t = self.lines("trace"); self.assertTrue(t[1].startswith("REFUSED")); self.assertEqual(t[2], "REFUSED [CatIservRpc]")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
