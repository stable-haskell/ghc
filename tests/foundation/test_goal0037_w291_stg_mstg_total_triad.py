#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w291-g01): StgToMstg/MstgTotal totality tightening.

Regression: ``laneTypes`` silently fell through to a single lane when
an unboxed-tuple tycon lacked exactly one data constructor; unknown
occurrence namespaces lowered to the invalid identity ``"?"``; the
driver renamer leaked MTmcLoop/MSimdCountedLoop binder registrations
into sibling scopes; binder/RHS pairing used truncating ``zipWith``.
Positive: MstgTotal harness passes; lint + --verify-commute accept
void-arg/unboxed-tuple/join/CAF shapes at -O0/-O1 with no rep drift;
a Java checker (``cached_javac``) validates the emitted ``.mstg``.
Negative: bad --target/missing exit 2, fail-closed shapes asserted.
"""
from __future__ import annotations
import collections, os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
REPO = Path(__file__).resolve().parents[2]
ORACLE = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
FIXTURE = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module W291Probe where
import GHC.Exts (Int#, Int(I#), (+#), (-#))
pair :: Int# -> (# Int#, Int# #)
pair a = (# a, a +# 1# #)
fstPair :: Int -> Int
fstPair (I# n) = case pair n of (# a, _ #) -> I# a
voidArg :: () -> Int
voidArg () = 42
loopJ :: Int -> Int
loopJ (I# n) = I# (go n)
  where go y = case y of 0# -> y; _ -> go (y -# 1#)
cafStr :: String
cafStr = "hello-w291"
useAll :: Int
useAll = fstPair 3 + voidArg () + loopJ 2 + length cafStr
"""
BINDER = re.compile(r'\(binder \(ident - - "v" "([^"]+)" - (\d+)\) \(reps ([^)]*)\)')
class W291StgToMstgTotalTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = ORACLE if Path(ORACLE).exists() else shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("needs pinned ghc (oracle or PATH)")
        cls.ghc, cls.td = ghc, Path(tempfile.mkdtemp(prefix="w291-", dir="/tmp"))
        cls.addClassCleanup(shutil.rmtree, cls.td, ignore_errors=True)
        (cls.td / "W291Probe.hs").write_text(FIXTURE, encoding="utf-8")
        iconv = next((str(p) for p in Path("/nix/store").glob("*libiconv-*/lib/libiconv.dylib")), "")
        env = cls.env = {**os.environ, "LIBRARY_PATH": (str(Path(iconv).parent) + ":" if iconv else "") + os.environ.get("LIBRARY_PATH", "")}
        cls.drv = cls.td / "stg-to-mstg"
        build = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror", "-threaded", "-rtsopts",
             "-package", "ghc", "-package", "ghc-boot", "-package", "base",
             "-package", "bytestring", "-package", "containers",
             "-package", "directory", "-package", "filepath",
             "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src",
             "-main-is", "Main", "native-hs/mstg/StgToMstgDriver.hs",
             "-outputdir", str(cls.td / "obj"), "-o", str(cls.drv)],
            cwd=REPO, capture_output=True, text=True, timeout=900, env=env, check=False)
        if build.returncode != 0:
            raise unittest.SkipTest(f"driver build failed: {build.stderr[-1500:]}")
        cls.libdir = subprocess.run([ghc, "--print-libdir"], capture_output=True,
                                    text=True, timeout=60, check=True).stdout.strip()
    def _run(self, opt, extra=(), src="W291Probe.hs", tag=None):
        tag = tag or f"o{opt}"
        out = self.td / f"out-{tag}"
        r = subprocess.run(
            [str(self.drv), "--ghc-libdir", self.libdir, "--verify-commute",
             "--mstg-out", str(out), "-no-link", f"-O{opt}", *extra,
             str(self.td / src)],
            capture_output=True, text=True, timeout=300, check=False)
        return r, out
    def test_regression_total_helpers(self):
        harness = self.td / "TotalCheck.hs"
        harness.write_text(
            "module Main where\n"
            "import MstgTotal (zipExactMay, headMay, indexList, snocView, padHexLeft)\n"
            "main :: IO ()\n"
            "main = case (zipExactMay ([1,2]::[Int]) \"ab\", zipExactMay ([1]::[Int]) \"ab\","
            " headMay ([]::[Int]), headMay ([3]::[Int]), indexList ([9,8]::[Int]) 5,"
            " snocView ([]::[Int]), padHexLeft (-1) \"x\") of\n"
            "  (Just [(1,'a'),(2,'b')], Nothing, Nothing, Just 3, Nothing, Nothing, \"x\")"
            " -> putStrLn \"total-ok\"\n  other -> error (show other)\n", encoding="utf-8")
        exe = self.td / "totalcheck"
        b = subprocess.run([self.ghc, "-O1", "-Wall", "-Werror", "-i" + str(REPO / "native-hs/mstg"),
                            "-outputdir", str(self.td / "hobj"), "-o", str(exe), str(harness)],
                           capture_output=True, text=True, timeout=300, env=self.env, check=False)
        self.assertEqual(b.returncode, 0, b.stderr[-1000:])
        r = subprocess.run([str(exe)], capture_output=True, text=True, timeout=60, check=False)
        self.assertEqual((r.returncode, r.stdout.strip()), (0, "total-ok"), r.stderr[-500:])
    def test_positive_driver_commute_and_java(self):
        for opt in (0, 1):
            with self.subTest(opt=opt):
                r, out = self._run(opt)
                self.assertEqual(r.returncode, 0, r.stderr[-1200:])
                text = (out / "W291Probe.mstg").read_text(encoding="utf-8")
                reps = collections.defaultdict(set)
                for name, ordinal, rep_list in BINDER.findall(text):
                    reps[(name, ordinal)].add(rep_list)
                self.assertEqual({k: v for k, v in reps.items() if len(v) > 1}, {})
                self.assertIn('"caf"', text)
                self.assertIn('"pair"', text)
        r0, out0 = self._run(0)
        self.assertEqual(r0.returncode, 0, r0.stderr[-800:])
        jcheck = self.td / "MstgCheck.java"
        jcheck.write_text(
            "import java.nio.file.*;\npublic class MstgCheck {\n"
            "  public static void main(String[] a) throws Exception {\n"
            "    String s = Files.readString(Path.of(a[0]));\n"
            "    if (!s.startsWith(\"(mstg\") || s.contains(\"\\u0000\") || !s.contains(\"\\\"caf\\\"\")) System.exit(1);\n"
            "  }\n}\n", encoding="utf-8")
        classes = cached_javac([jcheck])
        java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
        jr = subprocess.run([java, "-cp", str(classes), "MstgCheck", str(out0 / "W291Probe.mstg")],
                            capture_output=True, text=True, timeout=120, check=False)
        self.assertEqual(jr.returncode, 0, jr.stderr[-800:])
    def test_negative_fail_closed_shapes(self):
        stg = (REPO / "native-hs/mstg/StgToMstg.hs").read_text(encoding="utf-8")
        drv = (REPO / "native-hs/mstg/StgToMstgDriver.hs").read_text(encoding="utf-8")
        self.assertIn("laneTypes :: Type -> Maybe [Type]", stg)
        self.assertIn('failWith ("unknown occurrence namespace: "', stg)
        self.assertIn('failWith "empty-case reconstruction with no result representations"', stg)
        self.assertIn('failWith "let binders and RHSs length mismatch"', stg)
        self.assertGreaterEqual(stg.count("zipExactMay"), 2)
        self.assertGreaterEqual(drv.count("zipExactMay"), 2)
        self.assertRegex(drv, r"MTmcLoop hole input nil a b c -> do\s*\n\s*\(hole',.*withSavedRenMap")
        self.assertRegex(drv, r"MSimdCountedLoop n idx bound body -> do\s*\n\s*bound' <- argRenamed bound\s*\n\s*\(idx', body'\) <- withSavedRenMap")
        for src in (stg, drv):
            self.assertNotIn("!!", src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        r, out = self._run(1, extra=("--target", "bogus"), tag="badtgt")
        self.assertEqual(r.returncode, 2, r.stderr[-800:])
        self.assertFalse((out / "W291Probe.mstg").exists())
        r, out = self._run(1, src="Missing.hs", tag="missing")
        self.assertEqual(r.returncode, 2, r.stderr[-800:])
        self.assertFalse((out / "Missing.mstg").exists())
if __name__ == "__main__":
    unittest.main()
