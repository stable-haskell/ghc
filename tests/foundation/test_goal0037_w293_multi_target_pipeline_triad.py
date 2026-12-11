#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w293-g08: multi-target dispatch hardening triad (<=140 LOC).

Regression: (1) verifyArtifactMagic routed TargetX86_64Pe through the
ELF wildcard, refusing genuine MZ bytes and accepting misrouted ELF;
(2) linkModules accepted []/duplicate targets, emitting zero artifacts
silently, unlike pipeline twin validateTargetRequest; (3)
storeFourBundle accepted partial/duplicate sets despite its exact-four
contract; (4) the driver accepted empty --stem/--entry values.
Positive: all eight magics verify, link requests canonicalize, an exact
four-bundle round-trips in canonical order, fib runs 6765 from a real
jvm-jar, and a cached_javac checker validates PK/MZ/ELF signatures.
Negative: empty/duplicate link requests, partial bundles, and empty or
separator-bearing driver values fail closed with no artifacts."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"
SRC = [MSTG / n for n in ("StgMultiTargetDriver.hs", "StgMultiTargetPipeline.hs", "UnifiedMultiTargetLink.hs")]
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
BIN = ROOT / ".build/w293-g08/bin/ghc-stg-multitarget"; PROBE = ROOT / ".build/w293-g08/bin/probe"
OBJ = ROOT / ".build/w293-g08/obj"
FIB = ("{-# LANGUAGE MagicHash #-}\nimport GHC.Exts\nfib# :: Int# -> Int#\nfib# 0# = 0#\nfib# 1# = 1#\n"
       "fib# n = fib# (n -# 1#) +# fib# (n -# 2#)\n{-# NOINLINE entry #-}\n"
       "entry :: Int\nentry = I# (fib# 20#)\nmain :: IO ()\nmain = print entry\n")
PROBE_HS = r'''
import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import Control.Monad (unless)
import MstgAst; import PkgCasWriter (CasFingerprint, mkCasFingerprint)
import StgMultiTargetPipeline; import UnifiedMultiTargetLink
isLft :: Either String a -> Bool; isLft (Left _) = True; isLft (Right _) = False
mm :: MstgModule; mm = MstgModule "unit" "Main" "" "3.0" [] [] [] [] [] []
pk :: BS.ByteString; mz :: BS.ByteString; elf :: BS.ByteString; wasm :: BS.ByteString
bc :: BS.ByteString; macho :: BS.ByteString
pk = BS.pack [0x50,0x4B,3,4]; mz = BS.pack [0x4D,0x5A,9,9]; elf = BS.pack [0x7F,0x45,0x4C,0x46]
wasm = BS.pack [0,0x61,0x73,0x6D]; bc = BS.pack [0x42,0x43,0xC0,0xDE]; macho = BS.pack [0xCF,0xFA,0xED,0xFE]
fp :: CasFingerprint; fp = mkCasFingerprint "ghc-9.14" "rts-abi" "codegen-1"
opts :: PipelineOpts; opts = PipelineOpts "entry" allTargets False True
art :: MultiTarget -> BS.ByteString -> TargetArtifact; art t b = TargetArtifact t b mm
four :: [TargetArtifact]; four = [art TargetWasmGc wasm, art TargetCilDll mz, art TargetLlvmBc bc, art TargetJvmJar pk]
checks :: [Bool]; checks = [verifyArtifactMagic TargetX86_64Pe mz == Right ()
  , isLft (verifyArtifactMagic TargetX86_64Pe elf)
  , verifyArtifactMagic TargetArm64Macho macho == Right ()
  , verifyArtifactMagic TargetArm64Elf elf == Right () && verifyArtifactMagic TargetX86_64Elf elf == Right ()
  , isLft (validateLinkTargetRequest [])
  , isLft (validateLinkTargetRequest [LinkJvmJar, LinkJvmJar])
  , validateLinkTargetRequest [LinkWasmGc, LinkJvmJar] == Right [LinkJvmJar, LinkWasmGc]
  , isLft (linkModules defaultLinkOptions [] [mm])]
main :: IO (); main = do
  (dir:_) <- getArgs
  BS.writeFile (dir ++ "/pe.bin") mz; BS.writeFile (dir ++ "/elf.bin") elf
  partial <- storeFourBundle dir fp opts [mm] [art TargetJvmJar pk]
  dup <- storeFourBundle dir fp opts [mm] (art TargetJvmJar pk : four)
  exact <- storeFourBundle dir fp opts [mm] four
  loaded <- loadFourBundle dir fp opts [mm]
  let bundleOk = case loaded of Right pairs -> map fst pairs == [TargetJvmJar, TargetLlvmBc, TargetCilDll, TargetWasmGc]
                                Left _ -> False
      okAll = and checks && isLft partial && isLft dup && case exact of Right _ -> True; Left _ -> False
  unless (okAll && bundleOk) $ putStrLn "PROBEFAIL" >> exitFailure
  putStrLn "PROBEOK"
'''
MAGIC_JAVA = ("import java.nio.file.*;\npublic class MagicCheck { public static void main(String[] a) throws Exception {\n"
              " byte[][] w = {{0x50,0x4B,3,4},{0x4D,0x5A},{0x7F,0x45,0x4C,0x46}};\n"
              " for (int i = 0; i < 3; i++) { byte[] b = Files.readAllBytes(Path.of(a[i]));\n"
              "  for (int k = 0; k < w[i].length; k++) if (b[k] != w[i][k]) throw new AssertionError(i); }\n"
              " System.out.println(\"MAGICOK\"); }}")
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def ghc_cmd(main_hs, out_bin, pkgs):
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not found"
    inc = [f"-i{ROOT / d}" for d in ("native-hs/mstg", "native-hs/clr", "native-hs/codegen", "native-hs/jstg",
           "native-hs/llvm", "native-hs/wasmgc", "native-hs/declscc", "native-hs/driver", "native-hs/plan",
           "native-hs/native-cli", "native-hs/frontend-tools", "native-hs/ghcd")]
    sdk = Path("/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk")
    lf = ["-optl-isysroot", f"-optl{sdk}", f"-optl-L{sdk}/usr/lib"] if sdk.is_dir() else []
    pk = [x for p in pkgs for x in ("-package", p)]
    return [ghc, "--make", "-O0", "-Wall", "-Werror", "-j4", "-threaded", "-rtsopts", "-hide-all-packages",
            *pk, *inc, "-main-is", "Main", str(main_hs), "-outputdir", str(OBJ), *lf, "-o", str(out_bin)]
class MultiTargetPipelineW293Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w293-g08-"))
        (cls.tmp / "Probe.hs").write_text(PROBE_HS, encoding="utf-8")
        (cls.tmp / "Fib.hs").write_text(FIB, encoding="utf-8")
        (cls.tmp / "MagicCheck.java").write_text(MAGIC_JAVA, encoding="utf-8")
        cls.magic_cp = str(cached_javac([cls.tmp / "MagicCheck.java"]))
        jobs = ((cls.tmp / "Probe.hs", PROBE, ("base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array")),
                (SRC[0], BIN, ("ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array")))
        for main_hs, out_bin, pkgs in jobs:
            out_bin.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
            if not out_bin.is_file() or out_bin.stat().st_mtime < max(p.stat().st_mtime for p in SRC):
                r = run(ghc_cmd(main_hs, out_bin, pkgs), timeout=1500); assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        cls.libdir = run([str(PINNED) if PINNED.is_file() else "ghc", "--print-libdir"], 60).stdout.strip()
    def drive(self, out, *extra):
        return run([str(BIN), "--ghc-libdir", self.libdir, "--target=jvm-jar", "--entry", "entry",
                    "--out-dir", str(out), "--stem", "prog", "-no-link", "-O1", str(self.tmp / "Fib.hs"), *extra], timeout=300)
    def test_probe_magics_link_bundle(self):
        r = run([str(PROBE), str(self.tmp)], timeout=300)
        self.assertEqual((r.returncode, r.stdout.strip()), (0, "PROBEOK"), (r.stdout + r.stderr)[-2000:])
    def test_positive_jar_runs_and_java_magic_check(self):
        out = self.tmp / "out"; r = self.drive(out)
        self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-2000:])
        (self.tmp / "pe.bin").write_bytes(b"MZ\x09\x09"); (self.tmp / "elf.bin").write_bytes(b"\x7fELF")
        j = run([shutil.which("java"), "-jar", str(out / "prog.jar")], 120)
        self.assertEqual((j.returncode, j.stdout), (0, "6765\n"), j.stderr[-1000:])
        c = run([shutil.which("java"), "-cp", self.magic_cp, "MagicCheck", str(out / "prog.jar"),
                 str(self.tmp / "pe.bin"), str(self.tmp / "elf.bin")], 120)
        self.assertEqual((c.returncode, c.stdout.strip()), (0, "MAGICOK"), c.stderr[-1000:])
    def test_negative_driver_empty_and_separator_values(self):
        cases = (("stem", ["--stem", ""], ["--stem="]), ("entry", ["--entry", ""], ["--entry="]),
                 ("slash", ["--stem", "a/b"], ["--stem=a/b"]), ("outdir", ["--out-dir", ""], ["--out-dir="]))
        for label, old, new in cases:
            out = self.tmp / ("neg-" + label)
            args = [str(BIN), "--ghc-libdir", self.libdir, "--target=jvm-jar", "--entry", "entry",
                    "--out-dir", str(out), "--stem", "prog", "-no-link", "-O1", str(self.tmp / "Fib.hs")]
            i = args.index(old[0]); args[i:i + 2] = new
            r = run(args, timeout=300)
            self.assertEqual(r.returncode, 2, label + ": " + (r.stdout + r.stderr)[-800:])
            self.assertFalse(out.exists() and list(out.glob("*")), label)
    def test_surface_total_dispatch(self):
        drv, pipe, link = (p.read_text(encoding="utf-8") for p in SRC)
        self.assertIn("TargetX86_64Pe -> need [0x4D, 0x5A]", pipe); self.assertIn("validateLinkTargetRequest", link)
        self.assertIn("emptyValueRefusal", drv)
        for src in (drv, pipe, link):
            for banned in ("rawSystem", "readProcess", "callProcess"): self.assertNotIn(banned, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
