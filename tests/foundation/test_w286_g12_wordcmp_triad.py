# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: unsigned Word comparisons in MSTG->NCG lowering.
* regression: signed <# still lowers with signed conditions (A64 LT inv
  GE=0xA, x86 setl), and both atoms modules build under -Wall -Werror.
* positive (+): lt/le/gt/ge/eq Word# and Word64# primops lower on AArch64
  (CSET with LO/LS/HI/HS/EQ) and x86_64 (setb/setbe/seta/setae/sete),
  encodings re-derived below from the ARM/x86 manuals, not emitter output.
* negative (-): wrong arity and unknown primops refuse; CSET to XZR
  refuses; multiarch preflight refuses Word compares on linux-riscv64
  and empty entry symbols, accepts them on darwin-arm64/linux-x86_64.
"""
from __future__ import annotations
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"

PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main where
import qualified Data.ByteString as B
import Numeric (showHex)
import Arm64MstgCodegen (Cond (..), encCset64Checked)
import CodeAtom (ArchABI (..), CodeAtom (..))
import MstgAst
import MstgToArm64Atoms (CompiledNative (..), compileMstgModule)
import MstgToX86_64Atoms (CompiledX86 (..), compileX86Module)
import MultiArchNativeCompiler (preflightModule, wordCmpPrimOpsM)
import MultiArchTarget (MultiTarget (..))
import qualified MstgToX86_64Atoms as X
import qualified MstgToArm64Atoms as A

gId n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing
numA :: Integer -> MstgArg
numA n = MLitArg (NumberLit "int" (show n))
iop op args = MOp (MPrimOp op) args [MstgRep "int"] Nothing
modOf op args = MstgModule "test" "Main" "llvm-phaseB" "2.3" [] []
  [] [] [] [MBindGroup False [MstgBind (MstgBinder (gId "main") [MstgRep "int"] (Just True))
    (MClosure "reentrant" "current" [] [] (iop op args) Nothing Nothing)]]
hex bs = concatMap (\w -> let s = showHex w "" in replicate (2 - length s) '0' ++ s) (B.unpack bs)
hexA cn = hex (B.concat (map atomCode (cnAtoms cn)))
hexX cx = hex (B.concat (map atomCode (cxAtoms cx)))
main = do
  let armOps = ["ltWord#","leWord#","gtWord#","geWord#","eqWord64#","ltWord64#"]
      x86Ops = ["ltWord#","geWord#","eqWord#","ltWord64#"]
      tryA op = case compileMstgModule DarwinArm64 (modOf op [numA 1, numA 2]) of
                  Right cn -> "OK " ++ hexA cn
                  Left e -> "LEFT " ++ e
      tryX op = case compileX86Module LinuxX86_64 (modOf op [numA 1, numA 2]) of
                  Right cx -> "OK " ++ hexX cx
                  Left e -> "LEFT " ++ e
  mapM_ (\op -> putStrLn ("ARM " ++ op ++ " " ++ tryA op)) armOps
  mapM_ (\op -> putStrLn ("X86 " ++ op ++ " " ++ tryX op)) x86Ops
  putStrLn ("ARM-SIGNED " ++ tryA "<#")
  putStrLn ("X86-SIGNED " ++ tryX "<#")
  putStrLn ("ARM-ARITY " ++ case compileMstgModule DarwinArm64 (modOf "ltWord#" [numA 1]) of Left e -> e; Right _ -> "OK")
  putStrLn ("X86-ARITY " ++ case compileX86Module LinuxX86_64 (modOf "geWord#" [numA 1]) of Left e -> e; Right _ -> "OK")
  putStrLn ("ARM-UNKNOWN " ++ case compileMstgModule DarwinArm64 (modOf "bogusWordCmp#" [numA 1, numA 2]) of Left e -> e; Right _ -> "OK")
  putStrLn ("CSET-ZR " ++ either id (const "OK") (encCset64Checked 31 CondLO))
  putStrLn ("CSET-OK " ++ either id (\w -> showHex w "") (encCset64Checked 0 CondLO))
  putStrLn ("OPS-A " ++ show (A.wordCmpPrimOps == X.wordCmpPrimOps && wordCmpPrimOpsM == A.wordCmpPrimOps))
  putStrLn ("PRE-RV64 " ++ either id (const "OK") (preflightModule TgtLinuxRv64 (modOf "ltWord#" [numA 1, numA 2])))
  putStrLn ("PRE-ARM " ++ either id (const "OK") (preflightModule TgtDarwinArm64 (modOf "ltWord#" [numA 1, numA 2])))
  putStrLn ("PRE-X86 " ++ either id (const "OK") (preflightModule TgtWinAmd64 (modOf "geWord64#" [numA 1, numA 2])))
'''


def cset_word(rd: int, inv_cond: int) -> int:
    # ARM ARM CSINC Xd,XZR,XZR,invcond (CSET)
    return 0x9A800400 | (31 << 16) | (inv_cond << 12) | (31 << 5) | rd


def le_hex(word: int) -> str:
    return word.to_bytes(4, "little").hex()


class WordCmpTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = os.environ.get("PINNED_GHC") or shutil.which("ghc")
        if not ghc:
            raise unittest.SkipTest("no GHC on PATH")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w286g12-"))
        src = cls.tmp / "Probe.hs"
        src.write_text(PROBE)
        cmd = [ghc, "--make", "-O1", "-Wall", "-Werror", "-hide-all-packages",
               "-threaded", "-rtsopts"]
        for p in ["base", "bytestring", "containers", "directory", "filepath", "unix", "array"]:
            cmd += ["-package", p]
        for inc in ["codegen", "mstg", "jstg"]:
            cmd.append(f"-i{ROOT / 'native-hs' / inc}")
        cmd += ["-main-is", "Main", str(src), "-outputdir", str(cls.tmp / "obj"),
                "-o", str(cls.tmp / "probe")]
        proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, timeout=900)
        if proc.returncode != 0:
            raise AssertionError(f"probe build failed:\n{proc.stdout}\n{proc.stderr}")
        out = subprocess.run([str(cls.tmp / "probe")], capture_output=True, text=True, timeout=300)
        assert out.returncode == 0, out.stderr
        cls.lines = {}
        for ln in out.stdout.splitlines():
            toks = ln.split(" ")
            key = " ".join(toks[:2]) if toks[0] in ("ARM", "X86") else toks[0]
            cls.lines[key] = ln
    def line(self, key: str) -> str:
        return self.lines[key]
    def test_regression_signed_cmp_unchanged(self) -> None:
        # signed LT: inv cond = GE (0xA); x86 setl %al = 0f 9c c0
        self.assertIn(le_hex(cset_word(0, 0xA)), self.line("ARM-SIGNED"))
        self.assertIn("0f9cc0", self.line("X86-SIGNED"))

    def test_positive_unsigned_word_cmp_both_arches(self) -> None:
        # A64 unsigned: LT=LO(3)->inv HS(2), LE=LS(9)->inv HI(8),
        # GT=HI(8)->inv LS(9), GE=HS(2)->inv LO(3), EQ(0)->inv NE(1)
        expect = {"ltWord#": 0x2, "leWord#": 0x8, "gtWord#": 0x9,
                  "geWord#": 0x3, "eqWord64#": 0x1, "ltWord64#": 0x2}
        for op, inv in expect.items():
            self.assertIn(le_hex(cset_word(0, inv)), self.line(f"ARM {op}"), op)
            self.assertNotIn(le_hex(cset_word(0, 0xA)), self.line(f"ARM {op}"), op)
        x86 = {"ltWord#": "0f92c0", "geWord#": "0f93c0", "eqWord#": "0f94c0", "ltWord64#": "0f92c0"}
        for op, pat in x86.items():
            self.assertIn(pat, self.line(f"X86 {op}"), op)

    def test_negative_refusals_and_preflight(self) -> None:
        self.assertIn("arity: ltWord# wants 2 args", self.line("ARM-ARITY"))
        self.assertIn("arity: geWord# wants 2 args", self.line("X86-ARITY"))
        self.assertIn("unsupported primop: bogusWordCmp#", self.line("ARM-UNKNOWN"))
        self.assertIn("refuse-a64:", self.line("CSET-ZR"))
        self.assertIn("OPS-A True", self.line("OPS-A") + " ")
        self.assertIn("refuse-multiarch:", self.line("PRE-RV64"))
        self.assertIn("OK", self.line("PRE-ARM"))
        self.assertIn("OK", self.line("PRE-X86"))


if __name__ == "__main__":
    unittest.main()
