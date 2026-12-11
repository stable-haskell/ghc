#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w287-g06: unified multi-target routing triad (<=140 LOC).

Regression: repeated --target flags were last-wins in the driver and
the pipeline silently accepted duplicate legs, an empty target list,
mixed-MSTG-target inputs and duplicate entry units (the link path
refused all of these). Now every --target spelling resolves once
through Pipeline.parseTargetsStrict and every compile entry runs
validatePipelineInputs/validateTargetRequest before merge.

Positive: --target=jvm-jar --target=llvm-bc composes both legs from one
live GHC 9.14 StgTopBinding pass through MSTG 3.0 (zero rawSystem ghc);
the jar runs under HotSpot (6765) and opens via a cached_javac checker.
Negative: duplicate legs, all+member, unknown and empty spellings
exit 2 with no artifact; a missing entry binder exits 3.
"""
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
BIN = ROOT / ".build/w287-g06/bin/ghc-stg-multitarget"
OBJ = ROOT / ".build/w287-g06/obj"
FIB = ("{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\n"
       "fib# :: Int# -> Int#\nfib# 0# = 0#\nfib# 1# = 1#\n"
       "fib# n = fib# (n -# 1#) +# fib# (n -# 2#)\n"
       "{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (fib# 20#)\n"
       "main :: IO ()\nmain = print entry\n")
JARCHECK = ("import java.util.jar.*; import java.io.*; import java.util.*;\n"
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


class MultiTargetDriverTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = build_driver()
        cls.libdir = run([cls.ghc, "--print-libdir"], 60).stdout.strip()
        assert cls.libdir, "no ghc libdir"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w287-g06-"))
        (cls.tmp / "Fib.hs").write_text(FIB, encoding="utf-8")
        (cls.tmp / "JarCheck.java").write_text(JARCHECK, encoding="utf-8")
        cls.jarcheck_cp = str(cached_javac([cls.tmp / "JarCheck.java"]))

    def drive(self, args, stem="prog"):
        out = self.tmp / ("out-" + stem)
        return out, run([str(BIN), "--ghc-libdir", self.libdir, *args,
                         "--entry", "entry", "--out-dir", str(out), "--stem", stem,
                         "-no-link", "-O1", str(self.tmp / "Fib.hs")], timeout=600)

    def test_regression_duplicate_targets_fail_closed(self):
        for label, args in (("dup", ["--target=jvm-jar", "--target=jvm-jar"]),
                            ("all-member", ["--target=all", "--target=jvm-jar"]),
                            ("alias-dup", ["--target=jvm", "--target=jvm-jar"])):
            out, r = self.drive(args, stem=label)
            self.assertEqual(r.returncode, 2, label + ": " + (r.stdout + r.stderr)[-800:])
            self.assertFalse(out.exists() and list(out.glob("*.jar")), label)

    def test_positive_composed_targets_real_binaries(self):
        out, r = self.drive(["--target=jvm-jar", "--target=llvm-bc"], stem="prog")
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-2000:])
        jar = (out / "prog.jar").read_bytes(); bc = (out / "prog.bc").read_bytes()
        self.assertEqual(jar[:4], b"PK\x03\x04"); self.assertEqual(bc[:4], b"BC\xc0\xde")
        self.assertEqual(list(out.glob("*.jstg.json")), [])
        java = shutil.which("java"); self.assertIsNotNone(java)
        j = run([java, "-jar", str(out / "prog.jar")], 120)
        self.assertEqual((j.returncode, j.stdout), (0, "6765\n"), j.stderr[-1000:])
        c = run([java, "-cp", self.jarcheck_cp, "JarCheck", str(out / "prog.jar")], 120)
        self.assertEqual(c.returncode, 0, c.stderr[-1000:])
        self.assertTrue(c.stdout.startswith("JAROK "), c.stdout)

    def test_negative_unknown_empty_and_missing_entry(self):
        for label, args in (("bogus", ["--target=bogus"]), ("empty", ["--target="])):
            out, r = self.drive(args, stem=label)
            self.assertEqual(r.returncode, 2, label + ": " + (r.stdout + r.stderr)[-800:])
            self.assertFalse(out.exists() and list(out.glob("*")), label)

    def test_negative_missing_entry_binder(self):
        out = self.tmp / "out-noentry"
        r = run([str(BIN), "--ghc-libdir", self.libdir, "--target=llvm-bc",
                 "--entry", "noSuchBinder", "--out-dir", str(out), "--stem", "x",
                 "-no-link", str(self.tmp / "Fib.hs")], timeout=300)
        self.assertEqual(r.returncode, 3, (r.stdout + r.stderr)[-1500:])
        self.assertFalse((out / "x.bc").exists())

    def test_regression_unified_routing_surface(self):
        drv, pipe, link = (p.read_text(encoding="utf-8") for p in SRC)
        for needle in ("parseTargetsStrict", "validatePipelineInputs",
                       "validateTargetRequest", "sortMultiTargets",
                       "cross-target object mismatch", "duplicate entry unit"):
            self.assertIn(needle, pipe)
        self.assertIn("parseTargetsStrict", drv)
        for needle in ("multiTargetOfLinkTarget", "linkTargetsOfMultiTargets",
                       "targetProfile . multiTargetOfLinkTarget"):
            self.assertIn(needle, link)
        for src in (pipe, drv, link):
            for banned in ("rawSystem", "readProcess", "callProcess", "System.Process"):
                self.assertNotIn(banned, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
