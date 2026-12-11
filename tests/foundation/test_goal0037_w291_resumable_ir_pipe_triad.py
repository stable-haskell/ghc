#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w291-g04: lossless composable stdin/stdout MSTG pipes.
Regression (pre-fix): lenient thawAny and Unified stream door routed
truncated BMSTG prefixes to the text leg, roundTripMstgBytes lacked
the maxBmstgInputBytes bound, ghc-ir-pipe read stdin unbounded and
wrote stdout without binary mode/flush. Positive (+): canonical
bin/text (incl. astral string) survive hops bit-exact in all doors;
cached_javac Java canary checks BMSTG magic. Negative (-): empty,
prefix, trailing, bad version, non-canonical and oversized stdin
all refuse rc!=0, empty stdout.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build/w291-g04"; OBJ = BUILD / "obj"
BIN, PROBE = BUILD / "bin/ghc-ir-pipe", BUILD / "bin/probe"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in
         ("MstgCodec.hs", "ResumableIrPipeMain.hs", "UnifiedMstgPhasePipe.hs")]
SEED = ('(mstg 3 (module "probe" "Probe" "jvm25" "3.0") (header) (advisory)'
        ' (datacons) (tycons) (externals) (items (bind-group f (binds'
        ' (bind (binder (ident "probe" "Probe" "v" "f" - -) (reps) t)'
        ' (thunk (lit (number "int" "42"))))))))\n').encode()
SEED_ASTRAL = SEED.replace(b'(lit (number "int" "42"))', b'(lit (string "A\\ud83d\\ude00B"))')
MAGIC = b"BMSTG\x03\x00\x00"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import MstgCodec
import UnifiedMstgPhasePipe (decodeBmstgStreamChecked, maxBmstgInputBytes, roundTripMstgBytes)
seed :: BS.ByteString; seed = stringToUtf8 txt where
  txt = "(mstg 3 (module \"probe\" \"Probe\" \"jvm25\" \"3.0\") (header) (advisory) (datacons) (tycons) (externals) (items (bind-group f (binds (bind (binder (ident \"probe\" \"Probe\" \"v\" \"f\" - -) (reps) t) (thunk (lit (number \"int\" \"42\"))))))))\n"
v :: Either String a -> String; v (Left e) = "LEFT " ++ e; v (Right _) = "RIGHT"
main :: IO ()
main = case thawText seed of
  Left e -> putStrLn ("SEED-LEFT " ++ e)
  Right mm -> let bin = freezeBinary mm; txt = freezeText mm in mapM_ putStrLn
    [ "rtBin " ++ v (roundTripBinaryBytes bin), "rtTxt " ++ v (roundTripTextBytes txt)
    , "anyBin " ++ v (thawAnyLossless bin), "anyTxt " ++ v (thawAnyLossless txt)
    , "anyPrefix " ++ v (thawAny (BS.take 3 bin))
    , "anyLosslessPrefix " ++ v (thawAnyLossless (BS.take 3 bin))
    , "rtPipeBin " ++ v (roundTripMstgBytes bin), "rtPipeTxt " ++ v (roundTripMstgBytes txt)
    , "streamBin " ++ v (decodeBmstgStreamChecked bin), "streamTxt " ++ v (decodeBmstgStreamChecked txt)
    , "streamPrefix " ++ v (decodeBmstgStreamChecked (BS.take 3 bin))
    , "rtBound " ++ v (roundTripMstgBytes (BS.replicate (maxBmstgInputBytes + 1) 0)) ]
'''
PROBE_JAVA = """import java.nio.file.*;
public class BmstgProbe {
  public static void main(String[] a) throws Exception {
    byte[] b = Files.readAllBytes(Path.of(a[0]));
    byte[] m = {'B','M','S','T','G',3,0,0};
    for (int i = 0; i < m.length; i++) if (b[i] != m[i]) { System.out.println("BMSTG-BAD"); System.exit(2); }
    System.out.println("BMSTG-OK len=" + b.length); } }
"""
DIRS = ["mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc", "driver"]
PKGS = [x for p in "ghc ghc-boot base bytestring containers directory filepath process unix array".split() for x in ("-package", p)]
def run(cmd, data=None, timeout=300):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(ROOT))
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return os.environ.get("PINNED_GHC") or (hits[-1] if hits else "") or shutil.which("ghc") or ""
def find_jdk() -> Path:
    hits = sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java"))
    return Path(hits[-1]).parent if hits else Path(shutil.which("java") or "").parent
def build(src: Path, out: Path, stamp_name: str) -> Path:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    stamp = hashlib.sha256(HARNESS.encode() + b"".join(p.read_bytes() for p in OWNED) + src.read_bytes()).hexdigest()
    sf = BUILD / f"{stamp_name}.sha256"
    if out.is_file() and sf.is_file() and sf.read_text().strip() == stamp: return out
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
    flags = ["-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-rtsopts", *PKGS, *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS]]
    sdk = os.environ.get("SDKROOT", ""); flags += ["-optl-isysroot", f"-optl{sdk}"] if sdk and Path(sdk).is_dir() else []
    p = run([ghc, "--make", *flags, "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(out)], timeout=1500)
    assert p.returncode == 0, p.stderr.decode(errors="ignore")[-3000:]
    sf.write_text(stamp + "\n", encoding="utf-8"); return out
class ResumableIrPipeTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:  # build probe+pipe, derive canonical bin/text
        cls.tmp = tempfile.TemporaryDirectory(prefix="w291-g04-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        ps = BUILD / "ProbeMain.hs"; BUILD.mkdir(parents=True, exist_ok=True); ps.write_text(HARNESS, encoding="utf-8")
        cls.probe = build(ps, PROBE, "probe"); cls.pipe = build(OWNED[1], BIN, "pipe")
        cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        r = run([str(cls.probe)], timeout=300); assert r.returncode == 0, r.stderr[-500:]
        cls.d = dict(l.split(" ", 1) for l in r.stdout.decode().strip().splitlines())
        r = run([str(cls.pipe), "--phase=mstg"], data=SEED, timeout=120); assert r.returncode == 0, r.stderr[-500:]
        cls.bmstg = r.stdout; assert cls.bmstg.startswith(MAGIC)
        r = run([str(cls.pipe), "--phase=mstg", "--out-fmt=sexpr"], data=cls.bmstg, timeout=120); assert r.returncode == 0, r.stderr[-500:]
        cls.mstg = r.stdout
    def hop(self, args, data):
        r = run([str(self.pipe), *args], data=data, timeout=120)
        self.assertEqual((r.returncode, r.stderr), (0, b""), r.stderr[-400:]); return r.stdout
    def test_regression_door_parity_and_bounds(self) -> None:
        for k in ("anyPrefix", "anyLosslessPrefix", "streamPrefix"):
            self.assertIn("bad .bmstg magic", self.d[k], k); self.assertNotIn(".mstg node", self.d[k], k)
        self.assertIn("exceeds bound", self.d["rtBound"])
        pipe_src = OWNED[1].read_text(encoding="utf-8")
        for n in ("maxPipeInputBytes", "hSetBinaryMode", "hFlush"): self.assertIn(n, pipe_src)
        p = subprocess.Popen([str(self.pipe), "--phase=mstg"], stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE, cwd=str(ROOT))
        chunk = b"\0" * 1048576
        try:
            for _ in range(260): p.stdin.write(chunk)
            p.stdin.close()
        except BrokenPipeError: pass  # reader refused past the bound
        err, out = p.stderr.read(), p.stdout.read(); p.wait(timeout=120)
        self.assertNotEqual(p.returncode, 0); self.assertEqual(out, b""); self.assertIn(b"exceeds bound", err)
    def test_positive_lossless_hops_and_java_canary(self) -> None:
        for k in ("rtBin", "rtTxt", "anyBin", "anyTxt", "rtPipeBin", "rtPipeTxt", "streamBin", "streamTxt"):
            self.assertEqual(self.d[k], "RIGHT", k)
        self.assertEqual(self.hop(["--phase=mstg"], self.hop(["--phase=mstg"], self.bmstg)), self.bmstg)
        self.assertEqual(self.hop(["--phase=mstg", "--out-fmt=sexpr"], self.hop(["--phase=mstg", "--out-fmt=sexpr"], self.mstg)), self.mstg)
        self.assertEqual(self.hop(["--phase=opt-mstg", "-O0"], self.bmstg), self.bmstg)
        self.assertEqual(self.hop(["--phase=mstg", "--out-fmt=sexpr"], self.bmstg), self.mstg)
        self.assertEqual(self.hop(["--phase=mstg"], self.mstg), self.bmstg)
        b2 = self.hop(["--phase=mstg"], SEED_ASTRAL)
        m2 = self.hop(["--phase=mstg", "--out-fmt=sexpr"], b2)
        self.assertEqual(self.hop(["--phase=mstg", "--out-fmt=sexpr"], m2), m2)
        self.assertEqual(self.hop(["--phase=mstg"], b2), b2)
        self.assertEqual(self.hop(["--phase=mstg", "--out-fmt=sexpr"], b2), m2)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        bf = self.work / "probe.bmstg"; bf.write_bytes(self.bmstg)
        js = self.work / "BmstgProbe.java"; js.write_text(PROBE_JAVA, encoding="utf-8")
        cp = cached_javac([js], javac_bin=str(self.jdk / "javac"))
        out = run([str(self.jdk / "java"), "-cp", str(cp), "BmstgProbe", str(bf)], timeout=120)
        self.assertEqual((out.returncode, out.stdout.decode().strip()), (0, f"BMSTG-OK len={len(self.bmstg)}"), out.stderr[-400:])
    def test_negative_fail_closed(self) -> None:
        bad = bytearray(self.bmstg); bad[5] = 4
        for data in (b"", b"BMS", self.bmstg + b"\x00", bytes(bad)):
            r = run([str(self.pipe), "--phase=mstg"], data=data, timeout=120)
            self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")
        r = run([str(self.pipe), "--phase=mstg", "--out-fmt=sexpr"], data=self.mstg + b" ", timeout=120)
        self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")
        r = run([str(self.pipe), "--phase=opt-mstg", "-O0", "--out-fmt=sexpr"], data=SEED, timeout=120)
        self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")
if __name__ == "__main__":
    unittest.main()
