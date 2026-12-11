#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w292-g01: StackMapTable + deterministic JarWriter hardening (<=140 LOC).
Regression: STORED CRC mismatch emitted/read as valid; a [Long] vs [Int] join
(same count, different word depth) emitted a frame; digit-led/hyphenated frame
class names emitted unverifiable StackMapTables. Positive: correct-CRC jars
round-trip through java.util.jar, word-equal join and object/array casts emit
Java-verifiable ascending frames, raw/class emission deterministic.
Negative: bad CRC (write/read), word-depth conflict, malformed frame class
names, duplicate/traversal/control-char entries, CR/LF main class all refuse."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CG = ROOT / "native-hs/codegen"; BUILD = ROOT / ".build/w292-g01"
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as BS
import ClassFileWriter (writeCodeClass)
import FinishedMethod (FinishedMethod (..), FinishedOp (..), InfoKind (..), MethodInfo (..))
import JarWriter (ZipEntryRaw (..), crc32, readZipEntriesRaw, writeJar, writeJarWithManifestRaw)
import qualified LinkMetadata as LM
import System.Environment (getArgs); import System.Exit (exitFailure); import System.IO (hPutStrLn, stderr)
die m = hPutStrLn stderr m >> exitFailure
isLeft (Left _) = True; isLeft (Right _) = False
rawOk = ZipEntryRaw "a.txt" 0 (crc32 (BS.pack [104,101,108,108,111])) 5 (BS.pack [104,101,108,108,111])
rawBadCrc = ZipEntryRaw "a.txt" 0 0xDEADBEEF 5 (BS.pack [104,101,108,108,111])
rawDup = ZipEntryRaw "a.txt" 0 (crc32 (BS.pack [1])) 1 (BS.pack [1])
rawTrav = ZipEntryRaw "../x" 0 (crc32 (BS.pack [1])) 1 (BS.pack [1])
rawCtrl = ZipEntryRaw "a\nb.txt" 0 (crc32 (BS.pack [1])) 1 (BS.pack [1])
mk cast = FinishedMethod { fmBinding = LM.Identity "binding" "main" ":Main" "main" "v" Nothing Nothing
  , fmOwner = "hs/main/Probe", fmName = "b0", fmDescriptor = "(Lghcjvm/rts/Fiber;)I", fmDocHash = replicate 64 'a'
  , fmSrcHash = replicate 64 'b', fmMaxLocals = 3, fmInfos = [MethodInfo 0 Function "b0" 0 0 0 0 0 False]
  , fmCode = [FLdcInt 1, FIfNe "con", FLoadRef 1, FCheckCast cast, FStoreRef 2, FGoto "j", FLabel "con"
            , FLoadRef 1, FCheckCast cast, FStoreRef 2, FLabel "j", FLoadRef 2, FPop, FLdcInt 2, FIReturn] }
branch = mk "ghcjvm/rts/Con"; arrBranch = mk "[[J"
depthBad = (mk "ghcjvm/rts/Con") { fmCode = [FLdcInt 1, FIfNe "alt", FLdcLong 7, FGoto "join", FLabel "alt", FLdcInt 2, FLabel "join", FPop, FLdcInt 3, FIReturn] }
depthOk = (mk "ghcjvm/rts/Con") { fmCode = [FLdcInt 1, FIfNe "alt", FLdcLong 7, FGoto "join", FLabel "alt", FLdcInt 2, FI2L, FLabel "join", FPop2, FLdcInt 3, FIReturn] }
main = do
  args <- getArgs
  case args of
    ["jar", dir] -> do
      let jar1 = writeJarWithManifestRaw (Just "com.example.Main") [] [rawOk]
          jar2 = writeJarWithManifestRaw (Just "com.example.Main") [] [rawOk, ZipEntryRaw "b.txt" 0 (crc32 (BS.pack [9])) 1 (BS.pack [9])]
          jar2r = writeJarWithManifestRaw (Just "com.example.Main") [] [ZipEntryRaw "b.txt" 0 (crc32 (BS.pack [9])) 1 (BS.pack [9]), rawOk]
          negRaw r = isLeft (writeJarWithManifestRaw (Just "com.example.Main") [] [r])
          negClass c = isLeft (writeCodeClass "hs/main/Probe" [mk c])
      case jar1 of { Right b -> BS.writeFile (dir ++ "/good.jar") b; Left e -> die e }
      case (jar2, jar2r) of
        (Right x, Right y) -> BS.writeFile (dir ++ "/perm-a.jar") x >> BS.writeFile (dir ++ "/perm-b.jar") y
        (Left e, _) -> die e; (_, Left e) -> die e
      case (writeCodeClass "hs/main/Probe" [branch], writeCodeClass "hs/main/Probe" [branch]) of
        (Right x, Right y) | x == y -> BS.writeFile (dir ++ "/Probe.class") x
        _ -> die "class not deterministic"
      putStrLn (unlines
        [ "NEG-CRC " ++ show (negRaw rawBadCrc)
        , "NEG-DUPENTRY " ++ show (isLeft (writeJarWithManifestRaw (Just "com.example.Main") [] [rawOk, rawDup]))
        , "NEG-BADENTRY " ++ show (negRaw rawTrav)
        , "NEG-CTRL " ++ show (negRaw rawCtrl)
        , "NEG-MAINLF " ++ show (isLeft (writeJar (Just "bad\nMain") []))
        , "NEG-DEPTH " ++ show (isLeft (writeCodeClass "hs/main/Probe" [depthBad]))
        , "POS-DEPTH-EQ " ++ show (not (isLeft (writeCodeClass "hs/main/Probe" [depthOk])))
        , "NEG-DIGITCAST " ++ show (negClass "hs/main/9bad")
        , "NEG-HYPHCAST " ++ show (negClass "bad-name/X")
        , "NEG-BADCAST " ++ show (negClass "bad//name") ])
    ["zipcheck", file] -> do
      bytes <- BS.readFile file
      putStrLn ("READ-CORRUPT " ++ show (isLeft (readZipEntriesRaw bytes)) ++ " READ-OK " ++ show (not (isLeft (readZipEntriesRaw bytes))))
    ["arrayclass", file] -> case writeCodeClass "hs/main/Probe" [arrBranch] of
      Right b -> BS.writeFile file b
      Left e -> die e
    _ -> die "usage"
"""
JAVA = """
import java.lang.classfile.*; import java.lang.classfile.attribute.*; import java.nio.file.*; import java.util.jar.*; import java.io.*;
public class Probe292 { public static void main(String[] a) throws Exception {
  if (a[0].equals("frames")) { ClassModel m = ClassFile.of().parse(Files.readAllBytes(Path.of(a[1])));
    for (MethodModel mm : m.methods()) for (Attribute<?> at : mm.code().map(c -> c.attributes()).orElse(java.util.List.of()))
      if (at instanceof StackMapTableAttribute s) System.out.println("SMT " + mm.methodName() + " " + s.entries().size()); }
  else { try (JarFile jf = new JarFile(a[1])) { String body = new String(jf.getInputStream(jf.getEntry("a.txt")).readAllBytes(), java.nio.charset.StandardCharsets.UTF_8);
    System.out.println("BODY=" + body + " MC=" + jf.getManifest().getMainAttributes().getValue("Main-Class")); } } } }
"""
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def javap_frames(path):
    r = run([shutil.which("javap"), "-v", "-p", str(path)], timeout=300); assert r.returncode == 0, r.stderr
    blocks = []
    for l in r.stdout.splitlines():
        if "StackMapTable: number_of_entries" in l: blocks.append([])
        elif blocks and "frame_type" in l and int(l.split("=")[1].split("/")[0]) < 64: blocks[-1].append(int(l.split("=")[1].split("/")[0]))
        elif blocks and "offset_delta" in l: blocks[-1].append(int(l.split("=")[1]))
    return blocks
class ClassJarWriter292(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w292-g01-")); ghc = shutil.which("ghc"); assert ghc
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8"); BUILD.mkdir(parents=True, exist_ok=True)
        inc = [f"-i{ROOT}/native-hs/{d}" for d in ("codegen", "plan", "jstg", "driver", "mstg")]; pkgs = sum((["-package", x] for x in ("base", "bytestring", "containers", "directory", "filepath")), [])
        r = run([ghc, "--make", "-Wall", "-Werror", "-Wno-missing-signatures", "-O0", "-threaded", "-hide-all-packages", *pkgs,
                 *inc, "-main-is", "Main", str(cls.tmp / "Harness.hs"), "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")])
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]; cls.out = cls.tmp / "out"; cls.out.mkdir()
        r = run([str(BUILD / "harness"), "jar", str(cls.out)]); assert r.returncode == 0, r.stderr; cls.jarlog = r.stdout
        (cls.tmp / "Probe292.java").write_text(JAVA, encoding="utf-8"); cls.jcp = Path(cached_javac([cls.tmp / "Probe292.java"]))
    def harness(self, *a): return run([str(BUILD / "harness"), *a], timeout=300)
    def test_regression_fail_open_defects_refuse(self):
        for line in ("NEG-CRC True", "NEG-DEPTH True", "NEG-DIGITCAST True", "NEG-HYPHCAST True"):
            self.assertIn(line, self.jarlog, self.jarlog)
        good = bytearray((self.out / "good.jar").read_bytes()); i = good.index(b"hello"); good[i] = 120
        bad = self.tmp / "corrupt.jar"; bad.write_bytes(bytes(good))
        r = self.harness("zipcheck", str(bad)); self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("READ-CORRUPT True", r.stdout, r.stdout)
        r = self.harness("zipcheck", str(self.out / "good.jar")); self.assertIn("READ-OK True", r.stdout, r.stdout)
    def test_positive_jar_and_frames_verify(self):
        self.assertEqual((self.out / "perm-a.jar").read_bytes(), (self.out / "perm-b.jar").read_bytes())
        z = zipfile.ZipFile(self.out / "good.jar"); self.assertIsNone(z.testzip()); self.assertEqual(z.read("a.txt"), b"hello")
        java = shutil.which("java"); assert java
        r = run([java, "-cp", str(self.jcp), "Probe292", "zip", str(self.out / "good.jar")], timeout=300)
        self.assertEqual(r.returncode, 0, r.stderr); self.assertIn("BODY=hello MC=com.example.Main", r.stdout)
        self.assertIn("POS-DEPTH-EQ True", self.jarlog, self.jarlog)
        for name, mode in (("Probe.class", None), ("Arr.class", "arrayclass")):
            f1 = self.tmp / name
            if mode: self.assertEqual(self.harness(mode, str(f1)).returncode, 0)
            else: shutil.copy(self.out / "Probe.class", f1)
            self.assertEqual(f1.read_bytes()[:4], b"\xca\xfe\xba\xbe")
            r = run([java, "-cp", str(self.jcp), "Probe292", "frames", str(f1)], timeout=300); self.assertEqual(r.returncode, 0, r.stderr)
            blocks = javap_frames(f1); smt = [l.split() for l in r.stdout.splitlines() if l.startswith("SMT")]
            self.assertEqual({t[1] for t in smt}, {"run", "b0"}); self.assertEqual(len(blocks), len(smt))
            for (_, mname, count), deltas in zip(smt, blocks):
                offs = []; prev = -1
                for d in deltas: prev = prev + d + 1; offs.append(prev)
                self.assertTrue(offs and int(count) == len(offs) and all(x < y for x, y in zip(offs, offs[1:])), (mname, offs))
    def test_negative_fail_closed(self):
        for line in ("NEG-DUPENTRY True", "NEG-BADENTRY True", "NEG-CTRL True", "NEG-MAINLF True", "NEG-BADCAST True"):
            self.assertIn(line, self.jarlog, self.jarlog)
        self.assertIn("STORED CRC mismatch", (CG / "JarWriter.hs").read_text(encoding="utf-8"))
        self.assertIn("stack depth conflict", (CG / "ClassFileWriter.hs").read_text(encoding="utf-8"))
        self.assertIn("frame class name", (CG / "ClassFileWriter.hs").read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
