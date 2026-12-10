#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273-s10b: multi-module native LLVM e2e via ghc-ir-pipe only.
Regression: emit-target --target=llvm lowered one stdin MSTG module;
Main applying Lib.computeVal failed result-type inference (the
single-doc fixpoint cannot see the callee), so no purely-pipe
multi-module program could link natively.
Positive (+): BUST pair Lib(computeVal x = x+42) + Main(main =
computeVal 40) flows per module stg-to-mstg | opt-mstg, then one
emit-target --target=llvm --entry-module=Main --from-mstg-mod
Lib=FILE --from-mstg-mod Main=- lowers the whole program; clang
links it and stdout byte-equals native GHC 9.14 on the equivalent
.hs pair (b"82\\n"; Int-entry thunk main returns its value as exit
status, mkMainThunk convention rc=82); opt verify when present.
Negative (-): jvm multi-emit, two stdin members, duplicate member,
missing entry, stdin without '-' member, missing/garbage member
all fail closed with empty stdout. No Java; cached_javac n/a.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
PIPE_SRC = ROOT / "native-hs/mstg/ResumableIrPipeMain.hs"
BIN = ROOT / ".build/w273-s10b/bin/ghc-ir-pipe"
OBJ = ROOT / ".build/w273-s10b/obj"; POBJ = ROOT / ".build/w273-s10b/pobj"
PBIN = ROOT / ".build/w273-s10b/bin/bust-producer"
PRODUCER = ('module Main (main) where\nimport qualified Data.ByteString as BS\n'
            'import System.Environment (getArgs)\nimport DualWireCodec (freezeBin)\nimport PhaseIrs\n'
            'intT :: CoreType; intT = TyConApp intTyCon []\n'
            'mkU :: String -> Int -> PrimRep -> CoreType -> UstgId; mkU n i r t = UstgId n (Unique "v" i) t r stdIdInfo\n'
            'cv :: UstgId; cv = mkU "computeVal" 90 LiftedRep (FunTy intT (FunTy intT intT))\n'
            'xId :: UstgId; xId = mkU "x" 1 IntRep intT\n'
            'libMod :: UstgModule; libMod = UstgModule "Lib" [] [UstgNonRec cv (UstgFun (UstgClosure ReEntrant []) [xId] '
            '(UOp "+#" [UstgVarArg xId, UstgLitArg (MachInt 42 IntRep)]))]\n'
            'mainMod :: UstgModule; mainMod = UstgModule "Main" [] [UstgNonRec (mkU "main" 1 IntRep intT) '
            '(UstgThunk (UstgClosure Updatable []) (UApp cv [UstgLitArg (MachInt 40 IntRep)]))]\n'
            'main :: IO (); main = do a <- getArgs; BS.putStr (freezeBin (if a == ["Lib"] then libMod else mainMod))\n')
LIB_HS = "module Lib where\ncomputeVal :: Int -> Int\ncomputeVal x = x + 42\n"
MAIN_HS = "module Main where\nimport Lib (computeVal)\nmain :: IO ()\nmain = print (computeVal 40)\n"
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc")]
PKGS = [x for p in "ghc ghc-boot base bytestring containers directory filepath process unix array".split()
        for x in ("-package", p)]
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]


def run(cmd, data=None, timeout=900, cwd=None):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(cwd or ROOT))


def build(ghc, src, outdir, out, strict=True):
    stale = (not out.is_file() or out.stat().st_mtime <
             max(src.stat().st_mtime, PIPE_SRC.stat().st_mtime))
    if stale:
        outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
        flags = STRICT if strict else ["-Wall", "-Werror"]
        r = run([ghc, "--make", "-O1", *flags, "-threaded", "-rtsopts",
                 *PKGS, *INCS, "-main-is", "Main", str(src),
                 "-outputdir", str(outdir), "-o", str(out)], timeout=1500)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]


class MultimodNativeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (use pinned PATH)"
        cls.tmpd = tempfile.TemporaryDirectory(prefix="w273-s10b-")
        cls.addClassCleanup(cls.tmpd.cleanup); cls.tmp = Path(cls.tmpd.name)
        (cls.tmp / "Producer.hs").write_text(PRODUCER, encoding="utf-8")
        build(ghc, PIPE_SRC, OBJ, BIN); build(ghc, cls.tmp / "Producer.hs", POBJ, PBIN, strict=False)
        cls.bmstg = {}
        for mod in ("Lib", "Main"):
            bust = run([str(PBIN), mod], timeout=120)
            assert bust.returncode == 0 and bust.stdout[:4] == b"BUST", bust.stderr[-500:]
            cur = bust.stdout
            for args in (["--phase=stg-to-mstg", "--target=llvm"],
                         ["--phase=opt-mstg", "--target=llvm"]):
                r = run([str(BIN), *args], data=cur, timeout=300)
                assert r.returncode == 0, r.stderr.decode(errors="ignore")[-1500:]
                cur = r.stdout
            assert cur[:5] == b"BMSTG", cur[:8]; cls.bmstg[mod] = cur
        cls.libfile = cls.tmp / "Lib.bmstg"; cls.libfile.write_bytes(cls.bmstg["Lib"])
        src = cls.tmp / "src"; src.mkdir()
        (src / "Lib.hs").write_text(LIB_HS, encoding="utf-8"); (src / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        nat = run([ghc, "-O2", "-main-is", "Main", "-o", str(cls.tmp / "native"), "Main.hs",
                   "-outputdir", str(cls.tmp / "nobj")], timeout=600, cwd=src)
        assert nat.returncode == 0, nat.stderr.decode(errors="ignore")[-1500:]
        got = run([str(cls.tmp / "native")], timeout=120)
        assert got.returncode == 0 and got.stdout == b"82\n", got.stdout
        cls.native_out = got.stdout

    def emit(self, args, data):
        return run([str(BIN), "--phase=emit-target", *args], data=data, timeout=300)

    def test_positive_multimod_bc_links_and_matches_native(self):
        r = self.emit(["--target=llvm", "--entry-module=Main",
                       f"--from-mstg-mod=Lib={self.libfile}", "--from-mstg-mod", "Main=-"],
                      self.bmstg["Main"])
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[-1500:])
        bc = r.stdout; self.assertEqual(bc[:4], b"BC\xc0\xde"); self.assertGreater(len(bc), 100)
        path = self.tmp / "prog.bc"; path.write_bytes(bc)
        opt = shutil.which("opt")
        if opt:
            v = run([opt, "-passes=verify", "-disable-output", str(path)], timeout=180)
            self.assertEqual(v.returncode, 0, v.stderr.decode(errors="ignore")[-1000:])
        clang = shutil.which("clang"); self.assertIsNotNone(clang)
        link = run([clang, "-O2", str(path), "-lm", "-o", str(self.tmp / "prog")], timeout=300)
        self.assertEqual(link.returncode, 0, link.stderr.decode(errors="ignore")[-1500:])
        got = run([str(self.tmp / "prog")], timeout=120)
        self.assertEqual(got.stdout, self.native_out); self.assertEqual(got.returncode, 82)  # mkMainThunk convention

    def test_regression_surface_wired(self):
        src = PIPE_SRC.read_text(encoding="utf-8")
        for needle in ('"--from-mstg-mod="', '"--entry-module="', "emitMultiMods",
                       "lowerDocWithLayoutTarget", "annotateThunkReps", "opResultRep",
                       "unionAgreeing", "stripDeadMetadataBinds"):
            self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_negative_fail_closed(self):
        bad = self.tmp / "bad.bmstg"; bad.write_bytes(b"garbage-not-bmstg")
        cases = [
            (["--target=jvm", "--entry-module=Main", f"--from-mstg-mod=Lib={self.libfile}",
              "--from-mstg-mod=Main=-"], self.bmstg["Main"]),
            (["--target=llvm", "--entry-module=Main", "--from-mstg-mod=Lib=-",
              "--from-mstg-mod=Main=-"], self.bmstg["Main"]),
            (["--target=llvm", "--entry-module=Lib", f"--from-mstg-mod=Lib={self.libfile}",
              f"--from-mstg-mod=Lib={self.libfile}"], b""),
            (["--target=llvm", "--entry-module=Nope", f"--from-mstg-mod=Lib={self.libfile}",
              "--from-mstg-mod=Main=-"], self.bmstg["Main"]),
            (["--target=llvm", "--entry-module=Lib", f"--from-mstg-mod=Lib={self.libfile}"],
             self.bmstg["Main"]),
            (["--target=llvm", "--entry-module=Main", f"--from-mstg-mod=Lib={bad}",
              "--from-mstg-mod=Main=-"], self.bmstg["Main"]),
            (["--target=llvm", "--entry-module=Main", f"--from-mstg-mod=Lib={self.tmp / 'nope.bmstg'}",
              "--from-mstg-mod=Main=-"], self.bmstg["Main"]),
        ]
        for args, data in cases:
            r = self.emit(args, data)
            self.assertNotEqual(r.returncode, 0, args); self.assertEqual(r.stdout, b"", args)


if __name__ == "__main__":
    unittest.main()
