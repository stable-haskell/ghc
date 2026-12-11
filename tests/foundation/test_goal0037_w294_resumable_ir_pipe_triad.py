#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w294-g01: fail-closed composable ghc-ir-pipe resumption.
Regression (pre-fix): unknown dash flags dropped, unknown --target
defaulted to JVM, --lower-next dropped unknown --opt passes,
--from-mstg-mod members used unbounded BS.readFile, codec/unified
text thaws unbounded. Positive (+): canonical bin/text hops stay
bit-exact at jvm/llvm/absent targets, core --lower-next succeeds
without --opt, cached_javac canary verifies BMSTG magic. Negative
(-): bogus flag/target/pass and oversized streams refuse rc!=0.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, PROBE = ROOT / ".build/w294-g01", ROOT / ".build/w294-g01/bin/ghc-ir-pipe", ROOT / ".build/w294-g01/bin/probe"
OBJ = ROOT / ".build/w294-g01/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgCodec.hs", "ResumableIrPipeMain.hs", "UnifiedMstgPhasePipe.hs")]
SEED = ('(mstg 3 (module "probe" "Probe" "jvm25" "3.0") (header) (advisory)'
        ' (datacons) (tycons) (externals) (items (bind-group f (binds'
        ' (bind (binder (ident "probe" "Probe" "v" "f" - -) (reps) t)'
        ' (thunk (lit (number "int" "42"))))))))\n').encode()
MAGIC = b"BMSTG\x03\x00\x00"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import DualWireCodec (encodeBinary, toTree)
import MstgCodec
import PhaseIrs (CoreModule (..))
import System.Environment (getArgs)
import UnifiedMstgPhasePipe (decodeMstgBytes, maxBmstgInputBytes)
seed :: BS.ByteString; seed = stringToUtf8 txt where
  txt = "(mstg 3 (module \"probe\" \"Probe\" \"jvm25\" \"3.0\") (header) (advisory) (datacons) (tycons) (externals) (items (bind-group f (binds (bind (binder (ident \"probe\" \"Probe\" \"v\" \"f\" - -) (reps) t) (thunk (lit (number \"int\" \"42\"))))))))\n"
v :: Either String a -> String; v (Left e) = "LEFT " ++ e; v (Right _) = "RIGHT"
main :: IO ()
main = do
  (path : _) <- getArgs
  BS.writeFile path (encodeBinary "BCOR" (toTree (CoreModule "Empty" [] [] [] [])))
  let big = BS.replicate (maxBmstgInputBytes + 1) 0
  case thawText seed of
    Left e -> putStrLn ("SEED-LEFT " ++ e)
    Right mm -> let bin = freezeBinary mm; txt = freezeText mm in mapM_ putStrLn
      [ "rtBin " ++ v (roundTripBinaryBytes bin), "rtTxt " ++ v (roundTripTextBytes txt)
      , "decTxtBig " ++ v (decodeMstgBytes big), "thawTxtBig " ++ v (thawText big)
      , "thawBinBig " ++ v (thawBinary big) ]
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
FLAGS = ["-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists"]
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
    flags = [*FLAGS, "-threaded", "-rtsopts", *PKGS, *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS]]
    sdk = os.environ.get("SDKROOT", ""); flags += ["-optl-isysroot", f"-optl{sdk}"] if sdk and Path(sdk).is_dir() else []
    p = run([ghc, "--make", *flags, "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(out)], timeout=1500)
    assert p.returncode == 0, p.stderr.decode(errors="ignore")[-3000:]
    sf.write_text(stamp + "\n", encoding="utf-8"); return out
class ResumableIrPipeTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w294-g01-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        ps = BUILD / "ProbeMain.hs"; BUILD.mkdir(parents=True, exist_ok=True); ps.write_text(HARNESS, encoding="utf-8")
        cls.probe = build(ps, PROBE, "probe"); cls.pipe = build(OWNED[1], BIN, "pipe")
        cls.jdk = find_jdk(); assert (cls.jdk / "java").is_file(), "temurin java not found"
        cls.bcor = cls.work / "empty.bcor"
        r = run([str(cls.probe), str(cls.bcor)], timeout=300); assert r.returncode == 0, r.stderr[-500:]
        cls.d = dict(l.split(" ", 1) for l in r.stdout.decode().strip().splitlines())
        r = run([str(cls.pipe), "--phase=mstg"], data=SEED, timeout=120); assert r.returncode == 0, r.stderr[-500:]
        cls.bmstg = r.stdout; assert cls.bmstg.startswith(MAGIC)
        r = run([str(cls.pipe), "--phase=mstg", "--out-fmt=sexpr"], data=cls.bmstg, timeout=120); assert r.returncode == 0, r.stderr[-500:]
        cls.mstg = r.stdout
    def hop(self, args, data):
        r = run([str(self.pipe), *args], data=data, timeout=120)
        self.assertEqual((r.returncode, r.stderr), (0, b""), r.stderr[-400:]); return r.stdout
    def refused(self, args, data, needle):
        r = run([str(self.pipe), *args], data=data, timeout=120)
        self.assertNotEqual(r.returncode, 0, args); self.assertEqual(r.stdout, b"", args)
        self.assertIn(needle, r.stderr, args)
    def test_regression_fail_open_doors_close(self) -> None:
        for k in ("decTxtBig", "thawTxtBig", "thawBinBig"):
            self.assertIn("exceeds bound", self.d[k], k)
        self.refused(["--phase=mstg", "--bogus-flag"], SEED, b"unknown pipe flag")
        self.refused(["--phase=mstg", "--ligar"], SEED, b"unknown pipe flag")
        self.refused(["--phase=opt-mstg", "--target=llv"], SEED, b"unknown --target")
        self.refused(["--phase=mstg", "--target=llv"], SEED, b"unknown --target")
        self.refused(["--phase=core", "--lower-next", "--opt=boguspass"], self.bcor.read_bytes(), b"installToDos: unknown pass")
        pipe_src = OWNED[1].read_text(encoding="utf-8")
        for n in ("unknown pipe flag", "readBoundedHandle", "Note [W294 fail-closed pipe composition]"): self.assertIn(n, pipe_src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_positive_lossless_hops_and_java_canary(self) -> None:
        for k in ("rtBin", "rtTxt"): self.assertEqual(self.d[k], "RIGHT", k)
        self.assertEqual(self.hop(["--phase=mstg"], self.hop(["--phase=mstg"], self.bmstg)), self.bmstg)
        self.assertEqual(self.hop(["--phase=mstg", "--out-fmt=sexpr"], self.mstg), self.mstg)
        for tgt in ("jvm", "llvm"):
            self.assertEqual(self.hop(["--phase=opt-mstg", f"--target={tgt}", "-O0"], self.bmstg), self.bmstg)
        self.assertEqual(self.hop(["--phase=opt-mstg", "-O0"], self.bmstg), self.bmstg)
        self.assertEqual(self.hop(["--phase=mstg"], self.mstg), self.bmstg)
        self.assertEqual(self.hop(["--phase=mstg", "--out-fmt=sexpr"], self.bmstg), self.mstg)
        stg = self.hop(["--phase=core", "--lower-next"], self.bcor.read_bytes())
        self.assertTrue(stg.startswith(b"BSTG"), stg[:8])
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
        big = self.work / "big.bmstg"
        with open(big, "wb") as f: f.truncate(268435457)
        self.refused(["--phase=emit-target", "--target=llvm", f"--from-mstg-mod=Main={big}", "--entry-module=Main"], b"", b"exceeds bound")
        self.refused(["--phase=emit-target", "--target=llvm", f"--from-mstg-mod=Main={self.work}/missing.bmstg", "--entry-module=Main"], b"", b"cannot read member")
if __name__ == "__main__":
    unittest.main()
