#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w289-g03: deterministic jar ordering + StackMapTable (<=140 LOC).
Regression: preloadBootCache compared stored-link triples in travel order (pre-fix Left). Positive:
raw/splice emission is permutation-invariant, writeJar keeps pinned input order, frames ascend.
Negative: dup/surrogate/splice/class refuse."""
from __future__ import annotations
import shutil, struct, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CG = ROOT / "native-hs/codegen"; BUILD = ROOT / ".build/w289-g03"
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as BS
import ClassFileWriter (writeCodeClass)
import ExecutableJarAssembler (preloadBootCache, spliceExtraJarEntries)
import FinishedMethod (FinishedMethod (..), FinishedOp (..), InfoKind (..), MethodInfo (..))
import JarWriter (ZipEntryRaw (..), crc32, writeJar, writeJarWithManifestRaw)
import qualified LinkMetadata as LM
import System.Directory (createDirectoryIfMissing); import System.Environment (getArgs); import System.Exit (exitFailure); import System.IO (hPutStrLn, stderr)
die m = hPutStrLn stderr m >> exitFailure
isLeft (Left _) = True; isLeft (Right _) = False
entries = [("b/Z.class", BS.pack [2]), ("a/A.class", BS.pack [1]), ("META-INF/x.txt", BS.pack [3])]
raws = [ZipEntryRaw n 0 (crc32 b) (fromIntegral (BS.length b)) b | (n, b) <- entries]
branch = FinishedMethod { fmBinding = LM.Identity "binding" "main" "ArithSample" "arith" "v" Nothing Nothing
  , fmOwner = "hs/main/Probe", fmName = "b0", fmDescriptor = "(Lghcjvm/rts/Fiber;)I", fmDocHash = replicate 64 'a'
  , fmSrcHash = replicate 64 'b', fmMaxLocals = 3, fmInfos = [MethodInfo 0 Function "b0" 0 0 0 0 0 False]
  , fmCode = [FLdcInt 1, FIfNe "con", FLoadRef 1, FCheckCast "ghcjvm/rts/Thunk", FStoreRef 2, FGoto "j", FLabel "con"
            , FLoadRef 1, FCheckCast "ghcjvm/rts/Con", FStoreRef 2, FLabel "j", FLoadRef 2, FPop, FLdcInt 2, FIReturn] }
main = do
  args <- getArgs
  case args of
    ["jar", dir] -> do
      both "raw" (writeJarWithManifestRaw (Just "com.example.Main") [] raws) (writeJarWithManifestRaw (Just "com.example.Main") [] (reverse raws)) dir; case writeJar (Just "com.example.Main") entries of
        Right plain -> do
          BS.writeFile (dir ++ "/plain-a.jar") plain
          let ex = [("z/extra.txt", BS.pack [9]), ("m/extra.txt", BS.pack [8])]
          both "splice" (spliceExtraJarEntries ex plain) (spliceExtraJarEntries (reverse ex) plain) dir
          putStrLn ("NEG-SPLICE-DUP " ++ show (isLeft (spliceExtraJarEntries [("a/A.class", BS.pack [0])] plain)))
        Left e -> die e
      putStrLn ("NEG-DUP " ++ show (isLeft (writeJar Nothing [("a", BS.pack [1]), ("a", BS.pack [2])]))); putStrLn ("NEG-SURROGATE " ++ show (isLeft (writeJar Nothing [("\xD800\&x", BS.pack [1])])))
      putStrLn ("NEG-CLASS " ++ show (isLeft (writeCodeClass "bad.name" [branch]) && isLeft (writeCodeClass "hs/main/Probe" []) && isLeft (writeCodeClass "hs/main/Probe" [branch { fmCode = [FGoto "missing", FIReturn] }])))
    ["pruned", dir] -> do
      createDirectoryIfMissing True (dir ++ "/rts"); BS.writeFile (dir ++ "/rts/A.class") (BS.pack [1]); let links = [("b/.link.json", BS.pack [123, 125]), ("a/.link.json", BS.pack [123, 125])]
      case (writeJar Nothing links, writeJar Nothing (reverse links), writeJar Nothing [("org/bouncycastle/X.class", BS.pack [3])]) of
        (Right bootJ, Right permJ, Right depJ) -> do
          BS.writeFile (dir ++ "/boot.jar") bootJ; BS.writeFile (dir ++ "/perm.jar") permJ; BS.writeFile (dir ++ "/dep.jar") depJ
          r1 <- preloadBootCache (dir ++ "/boot.jar") (Just (dir ++ "/boot.jar")) (dir ++ "/dep.jar") (dir ++ "/rts") Nothing Nothing; r2 <- preloadBootCache (dir ++ "/boot.jar") (Just (dir ++ "/perm.jar")) (dir ++ "/dep.jar") (dir ++ "/rts") Nothing Nothing
          putStrLn ("PRELOAD-ORDERED " ++ show (not (isLeft r1))); putStrLn ("PRELOAD-PERMUTED " ++ show (not (isLeft r2)))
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
FRAMES = """
import java.lang.classfile.*; import java.lang.classfile.attribute.*; import java.nio.file.*; public class Frames { public static void main(String[] a) throws Exception { ClassModel m = ClassFile.of().parse(Files.readAllBytes(Path.of(a[0])));
  for (MethodModel mm : m.methods()) for (Attribute<?> at : mm.code().map(c -> c.attributes()).orElse(java.util.List.of())) if (at instanceof StackMapTableAttribute smt) System.out.println("SMT " + mm.methodName() + " " + smt.entries().size()); } }
"""
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def u2(b, o): return struct.unpack_from(">H", b, o)[0]
def u4(b, o): return struct.unpack_from(">I", b, o)[0]
def vts(b, o, n):
    for _ in range(n):
        t = b[o]; o += 1; o += 2 if t in (7, 8) else 0
        assert t <= 8, t
    return o
def frame_offsets(b):
    assert b[:4] == b"\xca\xfe\xba\xbe"; cp = {}; cnt = u2(b, 8); o = 10; i = 1
    while i < cnt:
        t = b[o]; o += 1
        if t == 1: ln = u2(b, o); cp[i] = b[o + 2:o + 2 + ln].decode(); o += 2 + ln
        elif t in (5, 6): o += 8; i += 1
        else: o += {7:2, 8:2, 15:3, 16:2, 19:2, 20:2, 3:4, 4:4, 9:4, 10:4, 11:4, 12:4, 17:4, 18:4}[t]
        i += 1
    o += 6; nf = u2(b, o); o += 2 + 2 * nf; nfd = u2(b, o); o += 2; out = {}
    for _ in range(nfd):
        o += 6; fa = u2(b, o); o += 2
        for _ in range(fa): o += 6 + u4(b, o + 2)
    nm = u2(b, o); o += 2
    for _ in range(nm):
        o += 2; name = cp[u2(b, o)]; o += 4; na = u2(b, o); o += 2
        for _ in range(na):
            ai, ln = u2(b, o), u4(b, o + 2); o += 6
            if cp.get(ai) == "Code":
                o += 4; cl = u4(b, o); o += 4; o += cl + 2; ca = u2(b, o); o += 2
                for _ in range(ca):
                    ci, cl2 = u2(b, o), u4(b, o + 2); o += 6; body = o
                    if cp.get(ci) == "StackMapTable":
                        p = o + 2; prev = -1; offs = []
                        for _ in range(u2(b, o)):
                            ft = b[p]; p += 1
                            if ft < 64: d = ft
                            elif ft < 128: d = ft - 64; p = vts(b, p, 1)
                            elif ft == 247: d = u2(b, p); p += 2; p = vts(b, p, 1)
                            elif 248 <= ft <= 254: d = u2(b, p); p += 2; p = vts(b, p, ft - 251) if ft > 250 else p
                            elif ft == 255:
                                d = u2(b, p); p += 2; nl = u2(b, p); p += 2; p = vts(b, p, nl); ns = u2(b, p); p += 2; p = vts(b, p, ns)
                            else: raise AssertionError(f"frame type {ft}")
                            prev = prev + d + 1; offs.append(prev)
                        out[name] = offs
                    o = body + cl2
            else: o += ln
    return out
class JarAssemblerTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w289-g03-")); ghc = shutil.which("ghc"); assert ghc
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8"); BUILD.mkdir(parents=True, exist_ok=True)
        inc = [f"-i{ROOT}/native-hs/{d}" for d in ("codegen", "plan", "jstg", "driver", "mstg")]; pkgs = sum((["-package", x] for x in ("base", "bytestring", "containers", "directory", "filepath")), [])
        r = run([ghc, "--make", "-Wall", "-Werror", "-Wno-missing-signatures", "-O0", "-threaded", "-hide-all-packages", *pkgs,
                 *inc, "-main-is", "Main", str(cls.tmp / "Harness.hs"), "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")])
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]; cls.out = cls.tmp / "out"; cls.out.mkdir()
        r = run([str(BUILD / "harness"), "jar", str(cls.out)]); assert r.returncode == 0, r.stderr; cls.jarlog = r.stdout + run([str(BUILD / "harness"), "pruned", str(cls.out)]).stdout; (cls.tmp / "Frames.java").write_text(FRAMES, encoding="utf-8"); cls.fcp = Path(cached_javac([cls.tmp / "Frames.java"]))
    def harness(self, *a): return run([str(BUILD / "harness"), *a], timeout=300)
    def test_regression_permuted_entries_byte_identical(self):
        for tag in ("raw", "splice"):
            a, b = (self.out / f"{tag}-a.jar").read_bytes(), (self.out / f"{tag}-b.jar").read_bytes(); self.assertEqual(a, b, tag)
            z = zipfile.ZipFile(self.out / f"{tag}-a.jar"); self.assertIsNone(z.testzip()); names = z.namelist()
            self.assertEqual(names[0], "META-INF/MANIFEST.MF", (tag, names)); self.assertEqual(names[1:], sorted(names[1:]), (tag, names))
        plain = zipfile.ZipFile(self.out / "plain-a.jar").namelist(); self.assertEqual(plain, ["META-INF/MANIFEST.MF", "b/Z.class", "a/A.class", "META-INF/x.txt"]); self.assertIn("PRELOAD-PERMUTED True", self.jarlog); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_stackmap_frames_strictly_ascending(self):
        f1, f2 = self.tmp / "P1.class", self.tmp / "P2.class"
        self.assertEqual([self.harness("class", str(f)).returncode for f in (f1, f2)], [0, 0]); self.assertEqual(f1.read_bytes(), f2.read_bytes())
        java = shutil.which("java"); assert java; r = run([java, "-cp", str(self.fcp), "Frames", str(f1)], timeout=300)
        self.assertEqual(r.returncode, 0, r.stderr); smt = dict(l.split()[1:] for l in r.stdout.splitlines())
        frames = frame_offsets(f1.read_bytes()); self.assertEqual(set(frames), {"run", "b0"}); self.assertEqual(set(frames), set(smt))
        for name, offs in frames.items():
            self.assertTrue(offs and all(x < y for x, y in zip(offs, offs[1:])) and int(smt[name]) == len(offs), (name, offs))
    def test_negative_fail_closed(self):
        for line in ("NEG-DUP True", "NEG-SURROGATE True", "NEG-SPLICE-DUP True", "NEG-CLASS True", "PRELOAD-ORDERED True"): self.assertIn(line, self.jarlog)
        self.assertIn("frame label without flow state", (CG / "ClassFileWriter.hs").read_text(encoding="utf-8")); self.assertIn("sort [(zerPath e, zerCrc32 e, zerUncompSize e)", (CG / "ExecutableJarAssembler.hs").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
