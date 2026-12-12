#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w296-g03: unified multi-target dispatch hardening.

Builds the real ghc-stg-multitarget driver (pinned GHC 9.14, -Wall
-Werror, in-process) and drives one real .hs (fib20, entry=6765).
Positive: jvm-jar is a genuine PK jar (Java checker via cached_javac)
and runs under HotSpot. Regression: a driver flag in value position
(--entry --target) was silently consumed as the value; now exit 2
naming both flags. Negative: duplicate alias targets, unknown
targets, and flag-like --stem fail closed with no artifacts; source
pins total GhcdMain pickLibdir, named-duplicate validation, explicit
link tables, and the link artifact-set validator.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
PIPELINE = MSTG / "StgMultiTargetPipeline.hs"
LINK = MSTG / "UnifiedMultiTargetLink.hs"
DRIVER = MSTG / "StgMultiTargetDriver.hs"
GHCDMAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
BIN = ROOT / ".build/w296-g03/bin/ghc-stg-multitarget"
OBJ = ROOT / ".build/w296-g03/obj"
FIB = ("{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\n"
       "fib# :: Int# -> Int#\nfib# 0# = 0#\nfib# 1# = 1#\n"
       "fib# n = fib# (n -# 1#) +# fib# (n -# 2#)\n"
       "{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (fib# 20#)\n"
       "main :: IO ()\nmain = print entry\n")
JARCHECK = ("import java.nio.file.*; import java.util.zip.*;\n"
            "public class JarCheck { public static void main(String[] a) throws Exception {\n"
            " byte[] b = Files.readAllBytes(Path.of(a[0]));\n"
            " if (b.length < 4 || b[0] != 0x50 || b[1] != 0x4B) throw new AssertionError(\"no PK\");\n"
            " int n = 0; try (ZipFile z = new ZipFile(a[0])) { n = z.size(); }\n"
            " if (n == 0) throw new AssertionError(\"empty jar\");\n"
            " System.out.println(\"JAROK \" + n); } }\n")


def run(cmd, timeout=900):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)

def openssl_link_flags(platform=None, env=None, store_root="/nix/store"):
    """Linux: -optl-lcrypto plus -optl-L<dir> when an OpenSSL libcrypto.so
    dir resolves (mirrors mk/goal0037-stage12.mk: OPENSSL_LIB_DIR,
    OPENSSL_ROOT_DIR/lib, /nix/store/*openssl*-dev/lib then *openssl*/lib,
    /run/current-system/sw/lib). Darwin: [] (no -lcrypto needed). An
    explicit OPENSSL_LIB_DIR without libcrypto.so fails closed."""
    platform = sys.platform if platform is None else platform
    if not platform.startswith("linux"):
        return []
    env = os.environ if env is None else env
    libdir = env.get("OPENSSL_LIB_DIR", "")
    if libdir and not (Path(libdir) / "libcrypto.so").is_file():
        raise AssertionError(f"OPENSSL_LIB_DIR={libdir} has no libcrypto.so for -lcrypto")
    if not libdir and env.get("OPENSSL_ROOT_DIR"):
        cand = Path(env["OPENSSL_ROOT_DIR"]) / "lib"
        if (cand / "libcrypto.so").is_file():
            libdir = str(cand)
    if not libdir and Path(store_root).is_dir():
        for pat in ("*openssl*-dev/lib/libcrypto.so", "*openssl*/lib/libcrypto.so"):
            hits = sorted(Path(store_root).glob(pat))
            if hits:
                libdir = str(hits[0].parent); break
    if not libdir and Path("/run/current-system/sw/lib/libcrypto.so").is_file():
        libdir = "/run/current-system/sw/lib"
    return ([f"-optl-L{libdir}"] if libdir else []) + ["-optl-lcrypto"]

def build_driver() -> str:
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc")
    assert ghc, "pinned GHC 9.14 not found"
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    watched = [PIPELINE, DRIVER, LINK]
    stale = (not BIN.is_file()
             or BIN.stat().st_mtime < max(p.stat().st_mtime for p in watched))
    if stale:
        r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-j4", "-threaded", "-rtsopts",
                 "-package", "ghc", "-package", "ghc-boot", "-package", "base",
                 "-package", "bytestring", "-package", "containers", "-package", "directory",
                 "-package", "filepath", "-package", "process", "-package", "unix",
                 "-package", "array",
                 f"-i{MSTG}", f"-i{ROOT/'native-hs/driver'}", f"-i{ROOT/'native-hs/clr'}", f"-i{ROOT/'native-hs/codegen'}",
                 f"-i{ROOT/'native-hs/declscc'}", f"-i{ROOT/'native-hs/jstg'}",
                 f"-i{ROOT/'native-hs/llvm'}", f"-i{ROOT/'native-hs/wasmgc'}",
                 *openssl_link_flags(),
                 "-main-is", "Main", str(DRIVER),
                 "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    return ghc

class UnifiedDriverTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = build_driver()
        cls.libdir = run([cls.ghc, "--print-libdir"], 60).stdout.strip()
        assert cls.libdir, "no ghc libdir"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w296-g03-"))
        (cls.tmp / "Fib.hs").write_text(FIB, encoding="utf-8")
        (cls.tmp / "JarCheck.java").write_text(JARCHECK, encoding="utf-8")
        cls.jarcheck_cp = cached_javac([cls.tmp / "JarCheck.java"])

    def drive(self, args, out_name="prog.jar"):
        out = self.tmp / out_name
        r = run([str(BIN), "--ghc-libdir", self.libdir, *args,
                 str(self.tmp / "Fib.hs")], timeout=600)
        return out, r

    def test_positive_jvm_jar_runs_and_java_verifies(self):
        out, r = self.drive(["--target=jvm-jar", "--entry", "entry",
                             "-o", str(self.tmp / "prog.jar"), "-no-link"])
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-2000:])
        self.assertEqual(out.read_bytes()[:2], b"PK")
        java = shutil.which("java"); self.assertIsNotNone(java)
        j = run([java, "-jar", str(out)], 120)
        self.assertEqual((j.returncode, j.stdout), (0, "6765\n"), j.stderr[-1000:])
        c = run([java, "-cp", str(self.jarcheck_cp), "JarCheck", str(out)], 120)
        self.assertEqual(c.returncode, 0, c.stderr[-1000:])
        self.assertTrue(c.stdout.startswith("JAROK "), c.stdout)

    def test_regression_flag_like_value_refused_by_name(self):
        out = self.tmp / "swallowed.jar"
        r = run([str(BIN), "--ghc-libdir", self.libdir, "--target=jvm-jar",
                 "--entry", "--target", "jvm-jar", "-o", str(out), "-no-link",
                 str(self.tmp / "Fib.hs")], 120)
        self.assertEqual(r.returncode, 2, r.stdout + r.stderr)
        self.assertIn("--entry refuses flag-like value: --target", r.stderr)
        self.assertFalse(out.exists())

    def test_negative_duplicate_unknown_and_flaglike_stem(self):
        dup_o = self.tmp / "dup.jar"
        dup = run([str(BIN), "--ghc-libdir", self.libdir, "--target=jvm",
                   "--target=jvm-jar", "-o", str(dup_o), "-no-link",
                   str(self.tmp / "Fib.hs")], 120)
        self.assertEqual(dup.returncode, 2, dup.stdout + dup.stderr)
        self.assertIn("duplicate --target: jvm-jar", dup.stderr)
        self.assertFalse(dup_o.exists())
        bad_o = self.tmp / "bogus.out"
        bad = run([str(BIN), "--ghc-libdir", self.libdir, "--target=bogus",
                   "-o", str(bad_o), "-no-link", str(self.tmp / "Fib.hs")], 120)
        self.assertEqual(bad.returncode, 2, bad.stdout + bad.stderr)
        self.assertFalse(bad_o.exists())
        stem = run([str(BIN), "--ghc-libdir", self.libdir, "--target=jvm-jar",
                    "--out-dir", str(self.tmp / "od"), "--stem", "--opt-mstg",
                    "-no-link", str(self.tmp / "Fib.hs")], 120)
        self.assertEqual(stem.returncode, 2, stem.stdout + stem.stderr)
        self.assertIn("--stem refuses flag-like value: --opt-mstg", stem.stderr)

    def test_regression_source_pins_total_dispatch(self):
        main = GHCDMAIN.read_text(encoding="utf-8")
        self.assertNotIn("pure (last cs)", main)
        self.assertIn("validateTargetRequest resolved", main)
        pipe = PIPELINE.read_text(encoding="utf-8")
        self.assertIn('"duplicate --target: "', pipe)
        self.assertEqual(pipe.count("= llvmPhaseBProfile"), 5)
        link = LINK.read_text(encoding="utf-8")
        self.assertIn("validateLinkArtifactSet emitted", link)
        for leg in ("TargetArm64Elf = Nothing", "TargetLlvmBc = Nothing"):
            self.assertIn(leg, link)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
