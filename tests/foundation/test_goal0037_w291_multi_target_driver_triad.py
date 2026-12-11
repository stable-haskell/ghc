#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w291-g10: unified multi-target driver routing triad (<=140 LOC).

Regression: the pipeline path (compileModulesToTargets, used by the live
GHC 9.14 driver) merged modules without disambiguateTopBinders, while
UnifiedMultiTargetLink.prepareForLink disambiguated worker names before
merge. A two-module batch whose entry slice reaches two distinct
same-named top-level workers (Main.go and Lib.go) failed checkUniqueTopNames
(exit 3) on the driver path though the link path linked it. Now both paths
share Pipeline.prepareLinkedModule (disambiguate -> merge -> normalize ->
unbox -> prune -> uniqueness).

Positive: the two-module batch emits a real jvm-jar from one live
StgTopBinding pass (no .jstg.json, no rawSystem ghc), runs 42 under
HotSpot and passes a cached_javac JarFile checker; the single-module
fib kernel composes jvm-jar+llvm-bc (6765, BC magic).
Negative: duplicate and unknown --target spellings exit 2, no artifact. """
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
SRC = [MSTG / n for n in ("StgMultiTargetDriver.hs", "StgMultiTargetPipeline.hs",
                         "UnifiedMultiTargetLink.hs")]
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
BIN = ROOT / ".build/w291-g10/bin/ghc-stg-multitarget"
OBJ = ROOT / ".build/w291-g10/obj"
FIB = ("{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\n"
       "fib# :: Int# -> Int#\nfib# 0# = 0#\nfib# 1# = 1#\n"
       "fib# n = fib# (n -# 1#) +# fib# (n -# 2#)\n"
       "{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (fib# 20#)\n"
       "main :: IO ()\nmain = print entry\n")
LIB = ("{-# LANGUAGE MagicHash #-}\nmodule Lib where\nimport GHC.Exts\n"
       "{-# NOINLINE go #-}\ngo :: Int# -> Int#\ngo n = n +# 1#\n{-# NOINLINE libAnswer #-}\n"
       "libAnswer :: Int\nlibAnswer = I# (go 40#)\n")
MAIN2 = ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\n"
         "import Lib (libAnswer)\n"
         "{-# NOINLINE go #-}\ngo :: Int# -> Int#\ngo n = n +# 1#\n{-# NOINLINE entry #-}\n"
         "entry :: Int\nentry = case libAnswer of I# n -> I# (go n)\n"
         "main :: IO ()\nmain = print entry\n")
JARCHECK = ("import java.util.jar.*; import java.util.*;\n"
            "public class JarCheck { public static void main(String[] a) throws Exception {\n"
            "  var j = new JarFile(a[0]); var names = new ArrayList<String>();\n"
            "  j.stream().forEach(e -> names.add(e.getName()));\n"
            "  boolean ok = names.stream().anyMatch(n -> n.endsWith(\".class\"));\n"
            "  System.out.println(ok ? \"JAROK \" + names.size() : \"JARBAD \" + names); }}")


def run(cmd, timeout=900):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)


def build_driver() -> str:
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc")
    assert ghc, "pinned GHC 9.14 not found"
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    stale = not BIN.is_file() or BIN.stat().st_mtime < max(p.stat().st_mtime for p in SRC)
    if stale:
        inc = [f"-i{ROOT / d}" for d in ("native-hs/mstg", "native-hs/clr", "native-hs/codegen",
               "native-hs/jstg", "native-hs/llvm", "native-hs/wasmgc", "native-hs/declscc",
               "native-hs/driver", "native-hs/plan", "native-hs/native-cli",
               "native-hs/frontend-tools", "native-hs/ghcd")]
        sdk = Path("/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk")
        lf = ["-optl-isysroot", f"-optl{sdk}", f"-optl-L{sdk}/usr/lib"] if sdk.is_dir() else []
        r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-j4", "-threaded", "-rtsopts",
                 "-package", "ghc", "-package", "ghc-boot", "-package", "base",
                 "-package", "bytestring", "-package", "containers", "-package", "directory",
                 "-package", "filepath", "-package", "process", "-package", "unix",
                 "-package", "array", *inc, "-main-is", "Main", str(SRC[0]),
                 "-outputdir", str(OBJ), *lf, "-o", str(BIN)], timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    return ghc


class MultiTargetDriverW291Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = build_driver()
        cls.libdir = run([cls.ghc, "--print-libdir"], 60).stdout.strip()
        assert cls.libdir, "no ghc libdir"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w291-g10-"))
        (cls.tmp / "Fib.hs").write_text(FIB, encoding="utf-8")
        (cls.tmp / "Lib.hs").write_text(LIB, encoding="utf-8")
        (cls.tmp / "Main.hs").write_text(MAIN2, encoding="utf-8")
        (cls.tmp / "JarCheck.java").write_text(JARCHECK, encoding="utf-8")
        cls.jarcheck_cp = str(cached_javac([cls.tmp / "JarCheck.java"]))
    def drive(self, args, files, stem="prog"):
        out = self.tmp / ("out-" + stem)
        return out, run([str(BIN), "--ghc-libdir", self.libdir, *args,
                         "--entry", "entry", "--out-dir", str(out), "--stem", stem,
                         "-no-link", "-O1", f"-i{self.tmp}", *files], timeout=600)

    def test_regression_same_named_workers_two_modules(self):
        out, r = self.drive(["--target=jvm-jar"],
                            [str(self.tmp / m) for m in ("Lib.hs", "Main.hs")], stem="two")
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-2000:])
        jar = out / "two.jar"
        self.assertEqual(jar.read_bytes()[:4], b"PK\x03\x04")
        self.assertEqual(list(out.glob("*.jstg.json")), [])
        java = shutil.which("java"); self.assertIsNotNone(java)
        j = run([java, "-jar", str(jar)], 120)
        self.assertEqual((j.returncode, j.stdout), (0, "42\n"), j.stderr[-1000:])
        c = run([java, "-cp", self.jarcheck_cp, "JarCheck", str(jar)], 120)
        self.assertEqual(c.returncode, 0, c.stderr[-1000:])
        self.assertTrue(c.stdout.startswith("JAROK "), c.stdout)

    def test_positive_single_module_composed_targets(self):
        out, r = self.drive(["--target=jvm-jar", "--target=llvm-bc"],
                            [str(self.tmp / "Fib.hs")], stem="prog")
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-2000:])
        self.assertEqual((out / "prog.jar").read_bytes()[:4], b"PK\x03\x04")
        self.assertEqual((out / "prog.bc").read_bytes()[:4], b"BC\xc0\xde")
        j = run([shutil.which("java"), "-jar", str(out / "prog.jar")], 120)
        self.assertEqual((j.returncode, j.stdout), (0, "6765\n"), j.stderr[-1000:])

    def test_negative_duplicate_and_unknown_targets(self):
        for label, args in (("dup", ["--target=jvm-jar", "--target=jvm-jar"]),
                            ("bogus", ["--target=bogus"])):
            out, r = self.drive(args, [str(self.tmp / "Fib.hs")], stem=label)
            self.assertEqual(r.returncode, 2, label + ": " + (r.stdout + r.stderr)[-800:])
            self.assertFalse(out.exists() and list(out.glob("*")), label)

    def test_regression_unified_prepare_surface(self):
        drv, pipe, link = (p.read_text(encoding="utf-8") for p in SRC)
        self.assertGreaterEqual(pipe.count("prepareLinkedModule"), 5)
        self.assertIn("disambiguateTopBinders (poEntry opts) validated", pipe)
        self.assertIn("prepareLinkedModule", link)
        self.assertIn("parseTargetsStrict", drv)
        for src in (pipe, drv, link):
            for banned in ("rawSystem", "readProcess", "callProcess", "System.Process"):
                self.assertNotIn(banned, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
