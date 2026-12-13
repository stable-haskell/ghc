#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w290-g03: StackMapTable + deterministic manifest assembly (<=140 LOC).
Regression: cached prune compared link triples unsorted (permuted stored jar refused);
manifest extras accepted duplicate/reserved headers. Positive: frames strictly
ascending and Java-verifiable, manifest extras keep input order and round-trip
through java.util.jar.Manifest, raw jar emission permutation-invariant.
Negative: duplicate/reserved/bad-charset manifest headers and bad frame class refuse."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CG = ROOT / "native-hs/codegen"; BUILD = ROOT / ".build/w290-g03"
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as BS
import ClassFileWriter (writeCodeClass)
import EnvelopePackager (PackagedEnvelope (..))
import ExecutableJarAssembler (ExecutableJarSpec (..), assembleExecutableJarPrunedCachedBytes, preloadBootCache)
import FinishedMethod (FinishedMethod (..), FinishedOp (..), InfoKind (..), MethodInfo (..))
import JarWriter (ZipEntryRaw (..), crc32, writeJar, writeJarWithManifestRaw)
import qualified LinkMetadata as LM
import Data.Char (ord); import System.Directory (createDirectoryIfMissing); import System.Environment (getArgs); import System.Exit (exitFailure); import System.IO (hPutStrLn, stderr)
die m = hPutStrLn stderr m >> exitFailure
isLeft (Left _) = True; isLeft (Right _) = False
raws = [ZipEntryRaw n 0 (crc32 b) (fromIntegral (BS.length b)) b | (n, b) <- [("b/Z.class", BS.pack [2]), ("a/A.class", BS.pack [1])]]
mkBranch cast = FinishedMethod { fmBinding = LM.Identity "binding" "main" ":Main" "main" "v" Nothing Nothing
  , fmOwner = "hs/main/Probe", fmName = "b0", fmDescriptor = "(Lghcjvm/rts/Fiber;)I", fmDocHash = replicate 64 'a'
  , fmSrcHash = replicate 64 'b', fmMaxLocals = 3, fmInfos = [MethodInfo 0 Function "b0" 0 0 0 0 0 False]
  , fmCode = [FLdcInt 1, FIfNe "con", FLoadRef 1, FCheckCast cast, FStoreRef 2, FGoto "j", FLabel "con"
            , FLoadRef 1, FCheckCast cast, FStoreRef 2, FLabel "j", FLoadRef 2, FPop, FLdcInt 2, FIReturn] }
branch = mkBranch "ghcjvm/rts/Con"; badBranch = mkBranch "bad//name"
main = do
  args <- getArgs
  case args of
    ["jar", dir] -> do
      both "raw" (writeJarWithManifestRaw (Just "com.example.Main") [] raws) (writeJarWithManifestRaw (Just "com.example.Main") [] (reverse raws)) dir
      let jar = writeJarWithManifestRaw (Just "com.example.Main") [("Z-Last", "zval"), ("A-First", "aval")] raws
          neg k v = isLeft (writeJarWithManifestRaw (Just "com.example.Main") [(k, v)] raws)
      case jar of
        Right bytes -> BS.writeFile (dir ++ "/manifest.jar") bytes
        Left e -> die e
      putStrLn (unlines ["NEG-MANIFEST-RESERVED " ++ show (neg "Main-Class" "evil"), "NEG-MANIFEST-VERSION " ++ show (neg "Manifest-Version" "9"), "NEG-MANIFEST-DUPCASE " ++ show (isLeft (writeJarWithManifestRaw (Just "com.example.Main") [("X-A", "1"), ("x-a", "2")] raws)), "NEG-MANIFEST-BADNAME " ++ show (neg "Bad Name" "v"), "NEG-FBAD " ++ show (isLeft (writeCodeClass "hs/main/Probe" [badBranch]))])
    ["pruned", dir] -> do
      createDirectoryIfMissing True (dir ++ "/rts"); BS.writeFile (dir ++ "/rts/A.class") (BS.pack [1])
      let txt m = BS.pack (map (fromIntegral . ord) ("{\"bindings\":[],\"constructors\":[],\"format\":\"ghc-jvm-link\",\"module\":\"" ++ m ++ "\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"static_defs\":[],\"version\":3}"))
          linkEs = [("b/.link.json", txt "BootA"), ("a/.link.json", txt "BootB")]
          bootEs = linkEs ++ [("hs/X.class", BS.pack [9])]
          depEs = [("org/bouncycastle/X.class", BS.pack [3])]
      case (writeJar Nothing bootEs, writeJar Nothing linkEs, writeJar Nothing (reverse linkEs), writeJar Nothing depEs) of
        (Right bootJ, Right linksJ, Right permJ, Right depJ) -> do
          BS.writeFile (dir ++ "/boot.jar") bootJ; BS.writeFile (dir ++ "/links.jar") linksJ; BS.writeFile (dir ++ "/perm.jar") permJ; BS.writeFile (dir ++ "/dep.jar") depJ
          c1 <- preloadBootCache (dir ++ "/boot.jar") (Just (dir ++ "/links.jar")) (dir ++ "/dep.jar") (dir ++ "/rts") Nothing Nothing
          c2 <- preloadBootCache (dir ++ "/boot.jar") (Just (dir ++ "/perm.jar")) (dir ++ "/dep.jar") (dir ++ "/rts") Nothing Nothing
          let env = PackagedEnvelope { peUnit = "main", peModule = "Main", peOwner = "hs/main/Probe", peDocHash = replicate 64 'a', peSrcHash = replicate 64 'b', peMethods = [branch], peImports = [], peStatics = [], peDataBindings = [], peBindings = [LM.Binding (fmBinding branch) [] LM.KindFunction (Just 0) (Just 0) (Just []) Nothing Nothing Nothing], peImportRows = [], peStaticRows = [], peCtors = [], peStaticDefs = [], peBodyLiterals = [], peNonPublicLabels = [], peEntry = Just ("Main", fmBinding branch, 0) }
              spec = ExecutableJarSpec (dir ++ "/boot.jar") [env] "Main" "main" (dir ++ "/rts") (dir ++ "/dep.jar") Nothing Nothing
          case (c1, c2) of
            (Right cache1, Right cache2) -> case (assembleExecutableJarPrunedCachedBytes cache1 spec, assembleExecutableJarPrunedCachedBytes cache2 spec) of
              (Right x, Right y) -> do BS.writeFile (dir ++ "/cached-a.jar") x; BS.writeFile (dir ++ "/cached-b.jar") y; putStrLn "CACHED-PERMUTED True"
              (Left e, _) -> putStrLn ("CACHED-ERR " ++ e)
              (_, Left e) -> putStrLn ("CACHED-ERR " ++ e)
            (Left e, _) -> putStrLn ("CACHED-ERR " ++ e); (_, Left e) -> putStrLn ("CACHED-ERR " ++ e)
        _ -> die "fixture jars refused"
    ["class", file] -> case writeCodeClass "hs/main/Probe" [branch] of
      Right b -> BS.writeFile file b
      Left e -> die e
    _ -> die "usage"
  where
    both tag a b dir = case (a, b) of
      (Right x, Right y) -> do BS.writeFile (dir ++ "/" ++ tag ++ "-a.jar") x; BS.writeFile (dir ++ "/" ++ tag ++ "-b.jar") y
      (Left e, _) -> die e; (_, Left e) -> die e
"""
JAVA = """
import java.lang.classfile.*; import java.lang.classfile.attribute.*; import java.nio.file.*; import java.util.jar.*; import java.io.*;
public class Probe290 { public static void main(String[] a) throws Exception {
  if (a[0].equals("frames")) { ClassModel m = ClassFile.of().parse(Files.readAllBytes(Path.of(a[1])));
    for (MethodModel mm : m.methods()) for (Attribute<?> at : mm.code().map(c -> c.attributes()).orElse(java.util.List.of()))
      if (at instanceof StackMapTableAttribute s) System.out.println("SMT " + mm.methodName() + " " + s.entries().size()); }
  else { Manifest mf = new Manifest(new FileInputStream(a[1])); var at = mf.getMainAttributes();
    System.out.println("MC=" + at.getValue("Main-Class") + " Z=" + at.getValue("Z-Last") + " A=" + at.getValue("A-First")); } } }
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
class ClassJarWriterTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w290-g03-")); ghc = shutil.which("ghc"); assert ghc
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8"); BUILD.mkdir(parents=True, exist_ok=True)
        inc = [f"-i{ROOT}/native-hs/{d}" for d in ("codegen", "plan", "jstg", "driver", "mstg")]; pkgs = sum((["-package", x] for x in ("base", "bytestring", "containers", "directory", "filepath")), [])
        r = run([ghc, "--make", "-Wall", "-Werror", "-Wno-missing-signatures", "-O0", "-threaded", "-hide-all-packages", *pkgs,
                 *inc, "-main-is", "Main", str(cls.tmp / "Harness.hs"), "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")])
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]; cls.out = cls.tmp / "out"; cls.out.mkdir()
        r = run([str(BUILD / "harness"), "jar", str(cls.out)]); assert r.returncode == 0, r.stderr; cls.jarlog = r.stdout
        r2 = run([str(BUILD / "harness"), "pruned", str(cls.out)]); cls.jarlog += r2.stdout + r2.stderr
        (cls.tmp / "Probe290.java").write_text(JAVA, encoding="utf-8"); cls.jcp = Path(cached_javac([cls.tmp / "Probe290.java"]))
    def harness(self, *a): return run([str(BUILD / "harness"), *a], timeout=300)
    def test_regression_cached_prune_permuted_byte_identical(self):
        a, b = (self.out / "cached-a.jar").read_bytes(), (self.out / "cached-b.jar").read_bytes(); self.assertEqual(a, b)
        ra, rb = (self.out / "raw-a.jar").read_bytes(), (self.out / "raw-b.jar").read_bytes(); self.assertEqual(ra, rb)
        z = zipfile.ZipFile(self.out / "raw-a.jar"); self.assertIsNone(z.testzip()); names = z.namelist()
        self.assertEqual(names[0], "META-INF/MANIFEST.MF"); self.assertEqual(names[1:], sorted(names[1:]))
        self.assertIn("CACHED-PERMUTED True", self.jarlog, self.jarlog); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        mft = zipfile.ZipFile(self.out / "manifest.jar").read("META-INF/MANIFEST.MF"); self.assertLess(mft.index(b"Z-Last"), mft.index(b"A-First"))
    def test_positive_frames_ascending_and_manifest_roundtrip(self):
        f1 = self.tmp / "P1.class"; self.assertEqual(self.harness("class", str(f1)).returncode, 0)
        java = shutil.which("java"); assert java
        r = run([java, "-cp", str(self.jcp), "Probe290", "frames", str(f1)], timeout=300); self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(f1.read_bytes()[:4], b"\xca\xfe\xba\xbe"); blocks = javap_frames(f1)
        smt = [l.split() for l in r.stdout.splitlines() if l.startswith("SMT")]; self.assertEqual({t[1] for t in smt}, {"run", "b0"})
        self.assertEqual(len(blocks), len(smt))
        for (_, name, count), deltas in zip(smt, blocks):
            offs = []; prev = -1
            for d in deltas: prev = prev + d + 1; offs.append(prev)
            self.assertTrue(offs and int(count) == len(offs) and all(x < y for x, y in zip(offs, offs[1:])), (name, offs))
        mf = self.tmp / "MANIFEST.MF"; mf.write_bytes(zipfile.ZipFile(self.out / "manifest.jar").read("META-INF/MANIFEST.MF"))
        r = run([java, "-cp", str(self.jcp), "Probe290", "manifest", str(mf)], timeout=300)
        self.assertEqual(r.returncode, 0, r.stderr); self.assertIn("MC=com.example.Main Z=zval A=aval", r.stdout)
    def test_negative_fail_closed(self):
        for line in ("NEG-MANIFEST-RESERVED True", "NEG-MANIFEST-VERSION True", "NEG-MANIFEST-DUPCASE True", "NEG-MANIFEST-BADNAME True", "NEG-FBAD True"):
            self.assertIn(line, self.jarlog, self.jarlog)
        self.assertIn("duplicate manifest header", (CG / "JarWriter.hs").read_text(encoding="utf-8"))
        self.assertIn("sort [(zerPath e, zerCrc32 e, zerUncompSize e)", (CG / "ExecutableJarAssembler.hs").read_text(encoding="utf-8"))
        self.assertIn("frame class name", (CG / "ClassFileWriter.hs").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
