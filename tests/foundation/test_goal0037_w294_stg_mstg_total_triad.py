#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w294-g03: StgToMstg/StgToMstgDriver/MstgTotal total lowering triad.
Regression (pre-fix): renderK duplicate-key markers collided for distinct
objects (same "!invalid-key" key), and exact pairing had no non-truncating
remainder-preserving form (zip/zipWith fallbacks silently dropped binders).
Positive (+): exact pairing on equal lengths, hex/nat total decoders on
valid boundaries, valid renderK renders unchanged, live driver commute run.
Negative (-): odd/non-hex hex bytes, empty/non-digit/over-bound naturals,
out-of-range/duplicate renderK keys and mismatched pairings all refuse
without truncating or throwing."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build/w294-g03"; HBIN = BUILD / "harness"; HOBJ = BUILD / "hobj"; DBIN = BUILD / "stg-to-mstg"; DOBJ = BUILD / "dobj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("StgToMstg.hs", "StgToMstgDriver.hs", "MstgTotal.hs")]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures -Wno-type-defaults #-}
module Main (main) where
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Maybe (isNothing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import MstgTotal
import StgToMstg (K (..), renderK, renderKChecked)
die m = hPutStrLn stderr m >> exitFailure
need c m = if c then pure () else die m
dupA = KObj [("a", KNum 1), ("a", KNum 2)]; dupB = KObj [("a", KNum 3), ("a", KNum 4)]
regChecks = do
  need (renderK dupA /= renderK dupB) "dupkey-markers-collide" >> putStrLn "REG-DUPKEY-DISTINCT"
  need (zipExactOrRemainder [1,2,3] "ab" == ([(1,'a'),(2,'b')],[3],"")) "rem-a" >> putStrLn "REG-REMAINDER-KEPT"
  need (zipExactOrRemainder [1] "xyz" == ([(1,'x')],[],"yz")) "rem-b" >> putStrLn "REG-REMAINDER-B-KEPT"
posChecks = do
  need (zipExactOrRemainder [1,2] "ab" == ([(1,'a'),(2,'b')],[],"") && zipExactMay [1,2] "ab" == Just [(1,'a'),(2,'b')]) "exact" >> putStrLn "POS-EXACT-PAIR"
  need (decodeHexBytes "00ff10" == Just [0,255,16] && decodeHexByte "2a" == Just 42 && decodeHexByte "FF" == Just 255) "hex" >> putStrLn "POS-HEX-DECODE"
  need (and [(hexDigitChar i >>= hexNibbleValue) == Just i | i <- [0..15]] && isNothing (hexDigitChar 16) && isNothing (hexDigitChar (-1))) "nib" >> putStrLn "POS-NIBBLE-ROUNDTRIP"
  need (parseNatBounded 99 "002" == Just 2 && parseNatBounded 99 "99" == Just 99 && parseNatBounded 99 "0" == Just 0) "nat" >> putStrLn "POS-NAT-PARSE"
  need (renderK (KObj [("b", KBool True), ("a", KArr [KNum 1, KStr "x"])]) == "{\"a\":[1,\"x\"],\"b\":true}") "render" >> putStrLn "POS-RENDER-OK"
  need (lastMay [1,2,3] == Just 3 && indexList "abc" 1 == Just 'b' && headMay "ab" == Just 'a' && snocView [1,2] == Just ([1],2)) "tot" >> putStrLn "POS-TOTAL-HELPERS"
negChecks = do
  need (all isNothing [decodeHexBytes "0", decodeHexBytes "zz", decodeHexBytes "0g"] && all isNothing [decodeHexByte "1", decodeHexByte "123", decodeHexByte "", hexNibbleValue 'g', hexNibbleValue '/']) "hex-neg" >> putStrLn "NEG-HEX-REFUSED"
  need (all isNothing [parseNatBounded 99 "", parseNatBounded 99 "-1", parseNatBounded 99 "12a", parseNatBounded 99 "100", parseNatBounded (-1) "0", parseNatBounded 99 " 1"]) "nat-neg" >> putStrLn "NEG-NAT-REFUSED"
  need (isNothing (zipExactMay [1] "ab") && isLeft (renderKChecked (KNum (-1))) && isLeft (renderKChecked (KNum 2147483648)) && isLeft (renderKChecked dupA)) "neg" >> putStrLn "NEG-REFUSALS-EXACT"
  need ("duplicate key" `isInfixOf` either id id (renderKChecked dupA) && "out of range" `isInfixOf` either id id (renderKChecked (KNum (-1)))) "neg-msg" >> putStrLn "NEG-DIAGNOSTICS"
main = getArgs >>= \args -> case args of
  ["reg"] -> regChecks
  ["pos"] -> posChecks
  ["neg"] -> negChecks
  _ -> die "usage"
'''
JAVA = """import java.nio.file.*; public class ReceiptProbe { public static void main(String[] a) throws Exception { String s = Files.readString(Path.of(a[0])); int ok = 0;
for (String t : new String[]{"REG-DUPKEY-DISTINCT","REG-REMAINDER-KEPT","REG-REMAINDER-B-KEPT","POS-EXACT-PAIR","POS-HEX-DECODE","POS-NIBBLE-ROUNDTRIP","POS-NAT-PARSE","POS-RENDER-OK","POS-TOTAL-HELPERS","NEG-HEX-REFUSED","NEG-NAT-REFUSED","NEG-REFUSALS-EXACT","NEG-DIAGNOSTICS","POS-DRIVER-OK"}) { if (!s.contains(t)) throw new AssertionError("missing " + t); ok++; } System.out.println("JAVA-OK " + ok); } }
"""
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def sdk_env() -> dict:
    env = dict(os.environ); sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"
    if Path(sdk).is_dir(): env["LIBRARY_PATH"] = (sdk + os.pathsep + env.get("LIBRARY_PATH", "")) if env.get("LIBRARY_PATH") else sdk
    return env
def build_harness(ghc: str) -> Path:
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if HBIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return HBIN
    BUILD.mkdir(parents=True, exist_ok=True); HOBJ.mkdir(parents=True, exist_ok=True)
    (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints", "-hide-all-packages", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "ghc", f"-i{ROOT}/native-hs/mstg", f"-i{ROOT}/native-hs/jstg", f"-i{ROOT}/frontend/src", "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(HOBJ), "-o", str(HBIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=sdk_env())
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return HBIN
def build_driver(ghc: str) -> Path:
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if DBIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp: return DBIN
    BUILD.mkdir(parents=True, exist_ok=True); DOBJ.mkdir(parents=True, exist_ok=True)
    cmd = [ghc, "--make", "-O1", "-Wall", "-Werror", "-Wincomplete-patterns", "-Wno-pattern-namespace-specifier", "-threaded", "-rtsopts", "-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", f"-i{ROOT}/native-hs/mstg", f"-i{ROOT}/native-hs/jstg", f"-i{ROOT}/frontend/src", f"-i{ROOT}/native-hs/driver", f"-i{ROOT}/native-hs/codegen", "-main-is", "Main", str(ROOT / "native-hs/mstg/StgToMstgDriver.hs"), "-outputdir", str(DOBJ), "-o", str(DBIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=sdk_env())
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return DBIN
class StgMstgTotalTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w294-g03-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        ghc = pinned_ghc(); assert ghc, "pinned GHC not found"; cls.ghc = ghc
        cls.hbin = build_harness(ghc); cls.dbin = build_driver(ghc); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        cls.out = {m: run([str(cls.hbin), m], cls.work, timeout=300) for m in ("reg", "pos", "neg")}
        libdir = run([ghc, "--print-libdir"], cls.work, timeout=60).stdout.strip()
        (cls.work / "Tiny.hs").write_text("module Tiny where\nf :: Int -> Int\nf x = x + 1\nmain :: IO ()\nmain = print (f 41)\n", encoding="utf-8")
        cls.dargs = [str(cls.dbin), "--ghc-libdir", libdir, "--mstg-out", str(cls.work / "out"), "-no-link"]
        cls.drv_ok = run([*cls.dargs, "--verify-commute", "-O1", "Tiny.hs"], cls.work, timeout=600, env=sdk_env())
    def check(self, mode, *tokens):
        p = self.out[mode]; self.assertEqual(p.returncode, 0, p.stderr[-1500:])
        for t in tokens: self.assertIn(t, p.stdout)
    def test_regression_dupkey_marker_and_remainder_pairing(self) -> None:
        self.check("reg", "REG-DUPKEY-DISTINCT", "REG-REMAINDER-KEPT", "REG-REMAINDER-B-KEPT")  # pre-fix: markers collide; truncating zip fallback
    def test_positive_total_decoders_renders_and_driver_commute(self) -> None:
        self.check("pos", "POS-EXACT-PAIR", "POS-HEX-DECODE", "POS-NIBBLE-ROUNDTRIP", "POS-NAT-PARSE", "POS-RENDER-OK", "POS-TOTAL-HELPERS")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertEqual(self.drv_ok.returncode, 0, (self.drv_ok.stdout + self.drv_ok.stderr)[-2000:])
        self.assertTrue((self.work / "out" / "Tiny.mstg").is_file() and (self.work / "out" / "Tiny.mstg").read_text(encoding="utf-8", errors="replace").find("jstg") >= 0)
        receipt = self.work / "receipt.txt"; receipt.write_text("\n".join(p.stdout for p in self.out.values()) + "\nPOS-DRIVER-OK\n", encoding="utf-8")
        src = self.work / "ReceiptProbe.java"; src.write_text(JAVA, encoding="utf-8")
        cp = cached_javac([src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "ReceiptProbe", str(receipt)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, "JAVA-OK 14"), out.stderr[-1000:])
    def test_negative_hex_nat_render_refusals_and_driver_usage(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.check("neg", "NEG-HEX-REFUSED", "NEG-NAT-REFUSED", "NEG-REFUSALS-EXACT", "NEG-DIAGNOSTICS")
        bad = run([str(self.dbin), "--target", "bogus", "-no-link"], self.work, timeout=120)
        self.assertEqual(bad.returncode, 2, (bad.stdout + bad.stderr)[-1000:]); self.assertIn("unknown --target", bad.stderr)
        nolink = run([str(self.dbin), "--mstg-out", str(self.work / "o2"), "Tiny.hs"], self.work, timeout=120)
        self.assertEqual(nolink.returncode, 2, (nolink.stdout + nolink.stderr)[-1000:]); self.assertIn("requires explicit -no-link", nolink.stderr)
if __name__ == "__main__": unittest.main()
