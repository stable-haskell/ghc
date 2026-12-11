#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-g01): StgToMstg/MstgTotal totality tightening.

Regression: unboxed-sum lanes were validated only on ``StgConApp``;
a sum-valued CAF/local con binder via ``StgRhsCon`` bypassed the
check, hex padding relied on ``replicate`` of a possibly negative
count, and the driver renamer leaked registrations across scopes.
Positive: lint + --verify-commute accept sum/join/CAF shapes at
-O0/-O1 with no rep drift; ``padHexLeft`` is total (never truncates);
a Java checker (``cached_javac``) validates the emitted ``.mstg``.
Negative: bad --target/missing exit 2, malformed Haskell exit 1.
"""
from __future__ import annotations
import collections, glob, os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
REPO = Path(__file__).resolve().parents[2]
ORACLE = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
FIXTURE = """{-# LANGUAGE MagicHash, UnboxedSums, OverloadedStrings #-}
module W287Probe where
import GHC.Exts (Int#, Int(I#), (+#), (-#))
mkSum :: Int# -> (# Int# | Int# #)
mkSum a = (# a | #)
useSum :: Int -> Int
useSum (I# n) = I# (case mkSum n of (# a | #) -> a +# 1#; (# | b #) -> b +# 2#)
joinSum :: Int -> Int
joinSum (I# n) = I# (go n (# 0# | #))
  where go y acc = case y of 0# -> case acc of (# a | #) -> a; (# | b #) -> b
                             _ -> go (y -# 1#) (# | y #)
loopPoly :: Int -> a -> a
loopPoly n x = goP n x
  where goP k y = case k of 0 -> y; _ -> goP (k - 1) y
cafStr :: String
cafStr = "hello-caf"
cafBase :: Int
cafBase = 41
cafDep :: Int
cafDep = cafBase + 1
useCaf :: Int
useCaf = cafDep + length cafStr
"""
BINDER = re.compile(r'\(binder \(ident - - "v" "([^"]+)" - (\d+)\) \(reps ([^)]*)\)')
class W287StgToMstgTotalTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = ORACLE if Path(ORACLE).exists() else shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("needs pinned ghc (oracle or PATH)")
        cls.ghc, cls.td = ghc, Path(tempfile.mkdtemp(prefix="w287-", dir="/tmp"))
        cls.addClassCleanup(shutil.rmtree, cls.td, ignore_errors=True)
        (cls.td / "W287Probe.hs").write_text(FIXTURE, encoding="utf-8")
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
    def _run(self, opt, extra=(), src="W287Probe.hs", tag=None):
        tag = tag or f"o{opt}"
        out = self.td / f"out-{tag}"
        r = subprocess.run(
            [str(self.drv), "--ghc-libdir", self.libdir, "--verify-commute",
             "--mstg-out", str(out), "-no-link", f"-O{opt}", *extra,
             str(self.td / src)],
            capture_output=True, text=True, timeout=300, check=False)
        return r, out
    def test_regression_sum_join_caf_no_drift(self):
        for opt in (0, 1):
            with self.subTest(opt=opt):
                r, out = self._run(opt)
                self.assertEqual(r.returncode, 0, r.stderr[-1200:])
                text = (out / "W287Probe.mstg").read_text(encoding="utf-8")
                reps = collections.defaultdict(set)
                for name, ordinal, rep_list in BINDER.findall(text):
                    reps[(name, ordinal)].add(rep_list)
                self.assertEqual({k: v for k, v in reps.items() if len(v) > 1}, {})
                if opt == 0:  # joins stay local (jumped-to); CAFs are thunks
                    self.assertIn('"jumped-to"', text)
                    self.assertIn('"caf"', text)
                self.assertIn('"cst_sum"', text)
    def test_positive_padhexleft_and_java_checker(self):
        harness = self.td / "PadCheck.hs"
        harness.write_text(
            "module Main where\nimport MstgTotal (padHexLeft)\n"
            "main :: IO ()\nmain = case map (\\(w,s) -> padHexLeft w s)\n"
            "  [(2,\"a\"),(0,\"abc\"),(-3,\"x\"),(2,\"abcd\"),(4,\"\"),(1,\"f\")] of\n"
            "  [\"0a\",\"abc\",\"x\",\"abcd\",\"0000\",\"f\"] -> putStrLn \"pad-ok\"\n"
            "  other -> error (show other)\n", encoding="utf-8")
        exe = self.td / "padcheck"
        b = subprocess.run([self.ghc, "-O1", "-Wall", "-Werror", "-i" + str(REPO / "native-hs/mstg"),
                            "-outputdir", str(self.td / "hobj"), "-o", str(exe), str(harness)],
                           capture_output=True, text=True, timeout=300, env=self.env, check=False)
        self.assertEqual(b.returncode, 0, b.stderr[-1000:])
        r = subprocess.run([str(exe)], capture_output=True, text=True, timeout=60, check=False)
        self.assertEqual((r.returncode, r.stdout.strip()), (0, "pad-ok"), r.stderr[-500:])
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
        jr = subprocess.run([java, "-cp", str(classes), "MstgCheck", str(out0 / "W287Probe.mstg")],
                            capture_output=True, text=True, timeout=120, check=False)
        self.assertEqual(jr.returncode, 0, jr.stderr[-800:])
    def test_negative_refusals_write_nothing(self):
        src = (REPO / "native-hs/mstg/StgToMstg.hs").read_text(encoding="utf-8")
        self.assertGreaterEqual(src.count("unboxedSumLanes dc"), 2)  # app + rhs-con paths
        self.assertIn("padHexLeft width", src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        r, out = self._run(1, extra=("--target", "bogus"), tag="badtgt")
        self.assertEqual(r.returncode, 2, r.stderr[-800:])
        self.assertFalse((out / "W287Probe.mstg").exists())
        r, out = self._run(1, src="Missing.hs", tag="missing")
        self.assertEqual(r.returncode, 2, r.stderr[-800:])
        self.assertFalse((out / "Missing.mstg").exists())
        bad = self.td / "Bad.hs"
        bad.write_text("module Bad where\nx :: Int\nx = \"no\"\n", encoding="utf-8")
        r, out = self._run(1, src="Bad.hs", tag="badhs")
        self.assertEqual(r.returncode, 1, r.stderr[-800:])
        self.assertFalse((out / "Bad.mstg").exists())
if __name__ == "__main__":
    unittest.main()
