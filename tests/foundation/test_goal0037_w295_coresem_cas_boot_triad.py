#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w295-g01: CoreSem*/CasBoot207 epoch keying + hit determinism.
Regression: unframed SCC digest concatenation, epochField counted Chars not
UTF-8 bytes, -isrc spellings partitioned the driver epoch, cache bound
ignored symbol rows. Positive (+): framed digests, hashlib-oracle byte
epochs, charged hit, alpha-equal driver hashes. Negative (-): semantic
flags partition, oversize/wrong-epoch/malformed refuse."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build/w295-g01"; HBIN = BUILD / "harness"; HOBJ = BUILD / "hobj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("CoreSemCache.hs", "CoreSemDriver.hs", "CoreSemHasher.hs", "CasBoot207.hs")]
HARNESS = r'''{-# OPTIONS_GHC -Wno-missing-signatures -Wno-type-defaults #-}
module Main (main) where
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import qualified CasBoot207 as C
import CoreSemCache
import CoreSemDriver (DriverConfig (..), ModuleHash (..), defaultDriverConfig, driverSemEpoch, hashCoreFiles)
import CoreSemHasher (HasherConfig (..), SccHash (..), defaultHasherConfig, frameEncs, sccDigest)
die m = hPutStrLn stderr m >> exitFailure; need c m = if c then pure () else die m
mustHash s = case hash256FromHex s of Right h -> h; Left _ -> zeroHash256
mustHex s = case C.parseHashHex s of Just h -> h; Nothing -> mustHex "0000000000000000"
h1 = mustHash (replicate 64 'a'); h2 = mustHash (replicate 64 'b'); cfg7 = defaultHasherConfig { hcEpoch = 7 }
frameBs encs = BL.toStrict (BB.toLazyByteString (frameEncs encs)); splitA = sccDigest 0x03 cfg7 2 [BS.pack [97,98], BS.pack [99]]; splitB = sccDigest 0x03 cfg7 2 [BS.pack [97], BS.pack [98,99]]
ha = mustHex "0123456789abcdef"; hb = mustHex "fedcba9876543210"; asciiEntries = [("b.hs", hb, ha), ("a.hs", ha, hb)]; uniEntries = [("caf\233.hs", ha, hb)]
epochOf es = case C.bootEpochDigest es of Just e -> C.epochHexText e; Nothing -> "NONE"
drvEpoch fs = driverSemEpoch defaultDriverConfig { dcExtraFlags = fs }
facts = SemOptFacts 1 False [] [] Nothing 0; entry = SemSummaryEntry h1 0 facts BS.empty Nothing []
symSmall = SymbolEntry 1 "u" "M" "f" "v" "F.hs" 1 1 1 1 h1 0; symBig = symSmall { symOcc = replicate 5000 'x' }
regChecks = do
  need (splitA /= splitB && frameBs [BS.pack [97,98], BS.pack [99]] /= frameBs [BS.pack [97], BS.pack [98,99]]) "framing" >> putStrLn "REG-FRAMING-SPLIT-DISTINCT"
  need (C.epochField "caf\233.hs" == "8:caf\233.hs" && C.utf8ByteLen "caf\233.hs" == 8 && C.utf8ByteLen "" == 0) "byte-len" >> putStrLn "REG-EPOCH-BYTE-LEN"
  need (drvEpoch ["-isrc"] == drvEpoch [] && drvEpoch ["-i=src"] == drvEpoch [] && drvEpoch ["-i", "src"] == drvEpoch [] && drvEpoch ["-i/Users/x"] == drvEpoch []) "spelling" >> putStrLn "REG-DRIVER-SPELLING-EQUAL"
  cache <- newCoreSemCacheEpoch 7 Nothing 16 1024; insertSemCache cache entry [symBig]; miss <- lookupSemCache cache h1 0
  need (miss == Nothing) "syms-charged" >> putStrLn "REG-CACHE-SYMS-CHARGED"
posChecks = do
  need (splitA == sccDigest 0x03 cfg7 2 [BS.pack [97,98], BS.pack [99]]) "stable" >> putStrLn "POS-DIGEST-STABLE"
  need (splitA /= sccDigest 0x02 cfg7 2 [BS.pack [97,98], BS.pack [99]] && splitA /= sccDigest 0x03 cfg7 { hcEpoch = 8 } 2 [BS.pack [97,98], BS.pack [99]] && splitA /= sccDigest 0x03 cfg7 3 [BS.pack [97,98], BS.pack [99]]) "drift" >> putStrLn "POS-DIGEST-DRIFT-DIFFERS"
  putStrLn ("POS-EPOCH-ASCII " ++ epochOf asciiEntries); putStrLn ("POS-EPOCH-UNI " ++ epochOf uniEntries)
  need (C.bootEpochDigest asciiEntries == C.bootEpochDigest (reverse asciiEntries)) "perm" >> putStrLn "POS-EPOCH-PERMUTATION"
  cache <- newCoreSemCacheEpoch 7 Nothing 16 1024; insertSemCache cache entry [symSmall]; hit <- lookupSemCache cache h1 0
  (n, bytesTotal, _, _) <- cacheStats cache
  need (hit == Just entry && n == 1 && bytesTotal == entryCostBytes entry [symSmall]) "charged-hit" >> putStrLn "POS-CACHE-HIT-CHARGED"
negChecks = do
  need (drvEpoch ["-imacros", "f.h"] /= drvEpoch [] && drvEpoch ["-imacrosf.h"] /= drvEpoch [] && drvEpoch ["-interactive"] /= drvEpoch [] && drvEpoch ["-i"] /= drvEpoch [] && drvEpoch ["-O2"] /= drvEpoch []) "semantic-partition" >> putStrLn "NEG-DRIVER-SEMANTIC-PARTITIONS"
  need (isLeft (C.verifyBootEpoch (C.EpochHex (replicate 64 'a')) asciiEntries) && C.bootEpochDigest [] == Nothing && C.bootEpochDigest [("a.hs", ha, hb), ("a.hs", ha, hb)] == Nothing && C.bootEpochDigest [("", ha, hb)] == Nothing) "boot-refuse" >> putStrLn "NEG-BOOT-REFUSALS"
  need (isLeft (C.verifyBootEpoch (C.EpochHex "junk") asciiEntries) && C.parseEpochHex (replicate 64 'A') == Nothing && C.parseEpochHex (replicate 16 'a') == Nothing) "boot-malformed" >> putStrLn "NEG-BOOT-MALFORMED-REFUSED"
  need (C.epochField "ab" ++ C.epochField "c" /= C.epochField "a" ++ C.epochField "bc") "field-injective" >> putStrLn "NEG-EPOCHFIELD-INJECTIVE"
  cache <- newCoreSemCacheEpoch 7 Nothing 16 1024; insertSemCacheEpoch cache 7 entry []
  wrong <- lookupSemCacheEpoch cache 8 h1 0; right <- lookupSemCacheEpoch cache 7 h1 0
  need (wrong == Nothing && right == Just entry) "wrong-epoch" >> putStrLn "NEG-CACHE-WRONG-EPOCH"
  insertSemCache cache entry { semHash = h2 } [symBig { symSem = h2 }]; (n, _, _, _) <- cacheStats cache
  need (n == 1) "oversize-refused" >> putStrLn "NEG-CACHE-OVERSIZE-REFUSED"
drvChecks libdir work = do
  let cfg = defaultDriverConfig { dcGhcLibdir = libdir }; sems hs = map (map shSem . mhSccs) hs
  r1 <- hashCoreFiles cfg [work </> "Tiny.hs"]; r2 <- hashCoreFiles cfg [work </> "Tiny.hs"]; r3 <- hashCoreFiles cfg [work </> "Tiny2.hs"]
  case (r1, r2, r3) of
    (Right m1, Right m2, Right m3) -> do
      need (sems m1 == sems m2 && not (null m1)) "drv-det" >> putStrLn "POS-DRIVER-HASH-DETERMINISTIC" >> need (sems m1 == sems m3) "drv-alpha" >> putStrLn "POS-DRIVER-ALPHA-EQUAL"
    (Left e, _, _) -> die e
    (_, Left e, _) -> die e
    (_, _, Left e) -> die e
main = getArgs >>= \args -> case args of
  ["reg"] -> regChecks
  ["pos"] -> posChecks
  ["neg"] -> negChecks
  ["drv", libdir, work] -> drvChecks libdir work
  _ -> die "usage"
'''
TOKENS = ["REG-FRAMING-SPLIT-DISTINCT", "REG-EPOCH-BYTE-LEN", "REG-DRIVER-SPELLING-EQUAL", "REG-CACHE-SYMS-CHARGED", "POS-DIGEST-STABLE", "POS-DIGEST-DRIFT-DIFFERS", "POS-EPOCH-PERMUTATION", "POS-CACHE-HIT-CHARGED", "POS-DRIVER-HASH-DETERMINISTIC", "POS-DRIVER-ALPHA-EQUAL", "NEG-DRIVER-SEMANTIC-PARTITIONS", "NEG-BOOT-REFUSALS", "NEG-BOOT-MALFORMED-REFUSED", "NEG-EPOCHFIELD-INJECTIVE", "NEG-CACHE-WRONG-EPOCH", "NEG-CACHE-OVERSIZE-REFUSED"]
JAVA = "import java.nio.file.*; public class ReceiptProbe { public static void main(String[] a) throws Exception { String s = Files.readString(Path.of(a[0])); int ok = 0;\nfor (String t : new String[]{" + ", ".join('"' + t + '"' for t in TOKENS) + "}) { if (!s.contains(t)) throw new AssertionError(\"missing \" + t); ok++; } System.out.println(\"JAVA-OK \" + ok); } }\n"
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")); return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def sdk_env() -> dict:
    env = dict(os.environ); sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib"
    if Path(sdk).is_dir(): env["LIBRARY_PATH"] = (sdk + os.pathsep + env.get("LIBRARY_PATH", "")) if env.get("LIBRARY_PATH") else sdk
    return env
def boot_oracle(entries) -> str:
    fld = lambda s: f"{len(s.encode())}:" + s
    return hashlib.sha256(("cas-boot207-epoch/1" + "".join(fld(p) + fld(hs) + fld(hm) for p, hs, hm in sorted(entries))).encode()).hexdigest()
def build_harness(ghc: str) -> Path:
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED)).hexdigest()
    if HBIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp: return HBIN
    BUILD.mkdir(parents=True, exist_ok=True); HOBJ.mkdir(parents=True, exist_ok=True); (BUILD / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    cmd = [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints", "-threaded", "-rtsopts", "-package", "ghc", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", f"-i{ROOT}/native-hs/mstg", "-main-is", "Main", str(BUILD / "Harness.hs"), "-outputdir", str(HOBJ), "-o", str(HBIN)]
    proc = subprocess.run(cmd, capture_output=True, text=True, cwd=str(ROOT), timeout=1200, env=sdk_env())
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return HBIN
class CoreSemCasBootTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w295-g01-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        ghc = pinned_ghc(); assert ghc, "pinned GHC not found"; cls.ghc = ghc
        cls.hbin = build_harness(ghc); cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        cls.out = {m: run([str(cls.hbin), m], cls.work, timeout=300) for m in ("reg", "pos", "neg")}
        libdir = run([ghc, "--print-libdir"], cls.work, timeout=60).stdout.strip()
        tmpl = "module Tiny where\nf :: Int -> Int\nf {b} = {b} + 1\nmain :: IO ()\nmain = print (f 41)\n"
        for n, b in (("Tiny.hs", "x"), ("Tiny2.hs", "y")): (cls.work / n).write_text(tmpl.format(b=b), encoding="utf-8")
        cls.drv = run([str(cls.hbin), "drv", libdir, str(cls.work)], cls.work, timeout=900, env=sdk_env())
    def check(self, mode, *tokens):
        p = self.out[mode]; self.assertEqual(p.returncode, 0, p.stderr[-1500:]); [self.assertIn(t, p.stdout) for t in tokens]
    def epoch_line(self, tag: str) -> str:
        hits = [l.split(None, 1)[1].strip() for l in self.out["pos"].stdout.splitlines() if l.startswith(tag + " ")]
        if not hits: self.fail(f"missing {tag} line")
        return hits[0]
    def test_regression_framing_byte_epoch_spelling_symcharge(self) -> None:
        self.check("reg", "REG-FRAMING-SPLIT-DISTINCT", "REG-EPOCH-BYTE-LEN", "REG-DRIVER-SPELLING-EQUAL", "REG-CACHE-SYMS-CHARGED")
    def test_positive_oracle_digests_driver_and_cache(self) -> None:
        self.check("pos", "POS-DIGEST-STABLE", "POS-DIGEST-DRIFT-DIFFERS", "POS-EPOCH-PERMUTATION", "POS-CACHE-HIT-CHARGED")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertEqual(self.drv.returncode, 0, (self.drv.stdout + self.drv.stderr)[-2000:])
        for t in ("POS-DRIVER-HASH-DETERMINISTIC", "POS-DRIVER-ALPHA-EQUAL"): self.assertIn(t, self.drv.stdout)
        ha, hb = "0123456789abcdef", "fedcba9876543210"; self.assertEqual(self.epoch_line("POS-EPOCH-ASCII"), boot_oracle([("a.hs", ha, hb), ("b.hs", hb, ha)]))
        self.assertEqual(self.epoch_line("POS-EPOCH-UNI"), boot_oracle([("café.hs", ha, hb)]))
        self.assertNotEqual(self.epoch_line("POS-EPOCH-UNI"), hashlib.sha256(("cas-boot207-epoch/1" + "7:café.hs" + "16:" + ha + "16:" + hb).encode()).hexdigest())
        receipt = self.work / "receipt.txt"; receipt.write_text("\n".join(p.stdout for p in self.out.values()) + "\n" + self.drv.stdout + "\n", encoding="utf-8")
        src = self.work / "ReceiptProbe.java"; src.write_text(JAVA, encoding="utf-8")
        cp = cached_javac([src], extra_flags=("-Xlint:all", "-Werror"), javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "ReceiptProbe", str(receipt)], self.work, timeout=120)
        self.assertEqual((out.returncode, out.stdout.strip()), (0, f"JAVA-OK {len(TOKENS)}"), out.stderr[-1000:])
    def test_negative_partitions_refusals_and_bounds(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.check("neg", "NEG-DRIVER-SEMANTIC-PARTITIONS", "NEG-BOOT-REFUSALS", "NEG-BOOT-MALFORMED-REFUSED", "NEG-EPOCHFIELD-INJECTIVE", "NEG-CACHE-WRONG-EPOCH", "NEG-CACHE-OVERSIZE-REFUSED")
if __name__ == "__main__": unittest.main()
