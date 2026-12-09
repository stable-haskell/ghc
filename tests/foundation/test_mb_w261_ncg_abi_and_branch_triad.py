#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for NCG ABI/branch extension (w261).

Slice w261 extends ``GHC.Driver.Backend.NcgEmitter``
(``native-hs/unified-ghc-backend/``) with, for both
``x86_64-unknown-linux`` (ELF, System V AMD64) and
``aarch64-apple-darwin`` (Mach-O, AAPCS64):

* 64-bit bitwise ops (``and``/``or``/``xor``) and shifts
  (``shl``/logical ``shr``/arithmetic ``sar``; the shift count is
  masked modulo 64 by both ISAs, which the emitter documents);
* 64-bit comparison ops materializing 0/1 (signed eq/ne/lt/le/gt/ge
  and unsigned ult/ule/ugt/uge);
* generalized conditional branches comparing two operands
  (``NcgCondCmp``) and multi-way ``NcgSwitch`` dispatch with
  duplicate/empty/out-of-range case refusal;
* 16-byte stack-frame alignment: let-slot reserves round up to a
  multiple of 16 on both ABIs, and x86_64 call sites pad ``%rsp``
  by 8 when the static spill parity would otherwise call with
  ``%rsp % 16 == 0`` instead of the SysV-required 8. AArch64 keeps
  ``sp`` 16-byte aligned at every ``bl`` (16-byte spill pairs).

Regression: exact byte-for-byte ``.s`` goldens for the pre-existing
``ncg_add2`` on both targets (unchanged emission), deterministic
re-emission, and a non-commutative operand-order probe
(``sub``/``sar``/``shr`` executed, not merely assembled).

Positive (+): the emitted ``.s`` assembles with real
``clang -c`` for both targets; ``llvm-readobj`` confirms ELF64
x86-64 and Mach-O ARM64 object shapes; ``llvm-objdump -d`` shows
the new native mnemonics; the Mach-O object links with a C harness
and executes on this arm64 Darwin host proving bitwise, shift
(including modulo-64 count masking), comparison, cond-cmp, switch
(including a >2**32 case literal and a negative case), let-frame
alignment and call-padding semantics. The x86_64 ELF object only
executes on an x86_64 host (skipped here otherwise).

Negative (-): duplicate/empty/over-budget switch cases,
out-of-range switch and compare literals, unbound variables in
compare/cond-cmp/switch positions, and over-deep compare nesting
all fail closed with a ``refus`` message -- never a silent
miscompilation.
"""

from __future__ import annotations

import platform
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BACKEND_SRC = ROOT / "native-hs" / "unified-ghc-backend" / "src"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

X86_TRIPLE = "x86_64-unknown-linux"
ARM_TRIPLE = "aarch64-apple-darwin"

EXPECTED_X86_ADD2 = """\
# ncg-emitter triple=x86_64-unknown-linux
# ncg-emitter flavor=elf-sysv
  .text
  .globl ncg_add2
  .type ncg_add2, @function
ncg_add2:
  pushq %rbp
  movq %rsp, %rbp
  movq %rdi, %r10
  pushq %r10
  subq $8, %rsp
  movq %rsi, %r10
  movq %r10, %r11
  addq $8, %rsp
  popq %r10
  addq %r11, %r10
  movq %r10, %rax
  popq %rbp
  ret
  .size ncg_add2, .-ncg_add2
"""

EXPECTED_ARM_ADD2 = """\
# ncg-emitter triple=aarch64-apple-darwin
# ncg-emitter flavor=macho-aapcs64
  .text
  .globl _ncg_add2
  .p2align 2
_ncg_add2:
  stp x29, x30, [sp, #-16]!
  mov x29, sp
  mov x9, x0
  str x9, [sp, #-16]!
  mov x9, x1
  mov x10, x9
  ldr x9, [sp], #16
  add x9, x9, x10
  mov x0, x9
  mov sp, x29
  ldp x29, x30, [sp], #16
  ret
"""

NEGATIVE_PROBES = [
    "dup-switch-case",
    "empty-switch",
    "big-switch-case",
    "many-switch-cases",
    "unbound-compare",
    "unbound-condcmp",
    "unbound-switch",
    "deep-compare",
    "big-compare-const",
]

DRIVER_HS = r"""-- SPDX-License-Identifier: Apache-2.0
-- Temporary triad driver for the w261 NCG extension (test-owned).
module Main (main) where

import GHC.Driver.Backend.NcgEmitter
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

p :: String -> NcgExpr
p name = NcgVal (NcgParam name)

c :: Integer -> NcgExpr
c value = NcgVal (NcgConst value)

binFn :: String -> NcgOp -> NcgFunction
binFn name op =
  NcgFunction { ncgFuncName = name, ncgFuncArgs = ["a", "b"]
              , ncgFuncBody = NcgArith op (p "a") (p "b") }

cmpFn :: String -> NcgCmp -> NcgFunction
cmpFn name op =
  NcgFunction { ncgFuncName = name, ncgFuncArgs = ["a", "b"]
              , ncgFuncBody = NcgCompare op (p "a") (p "b") }

addFn :: NcgFunction
addFn =
  NcgFunction { ncgFuncName = "ncg_add2", ncgFuncArgs = ["x", "y"]
              , ncgFuncBody = NcgArith NcgAdd (p "x") (p "y") }

subFn :: NcgFunction
subFn = binFn "ncg_sub2" NcgSub

condCmpFn :: NcgFunction
condCmpFn =
  NcgFunction { ncgFuncName = "ncg_clamp", ncgFuncArgs = ["a"]
              , ncgFuncBody =
                  NcgCondCmp NcgCLt (p "a") (c 0)
                    (c 0)
                    (NcgCondCmp NcgCGt (p "a") (c 10)
                       (c 10) (p "a")) }

switchFn :: NcgFunction
switchFn =
  NcgFunction { ncgFuncName = "ncg_switch3", ncgFuncArgs = ["v"]
              , ncgFuncBody =
                  NcgSwitch (p "v")
                    [(0, c 10), (1, c 11), (2, c 12)]
                    (c 99) }

switchBigFn :: NcgFunction
switchBigFn =
  NcgFunction { ncgFuncName = "ncg_switch_big", ncgFuncArgs = ["v"]
              , ncgFuncBody =
                  NcgSwitch (p "v")
                    [(5000000000, c 7), (-42, c 8)]
                    (c 9) }

mixFn :: NcgFunction
mixFn =
  NcgFunction { ncgFuncName = "ncg_mix", ncgFuncArgs = ["a", "b"]
              , ncgFuncBody =
                  NcgArith NcgAnd
                    (NcgArith NcgShl
                       (NcgArith NcgXor (p "a") (p "b")) (c 2))
                    (c 255) }

calleeFn :: NcgFunction
calleeFn =
  NcgFunction { ncgFuncName = "ncg_callee2", ncgFuncArgs = ["p1", "q1"]
              , ncgFuncBody = NcgArith NcgSub (p "p1") (p "q1") }

-- Three lets -> 24 slot bytes -> 32-byte aligned frame, with a call
-- evaluated in the innermost body (call-parity padding on x86_64).
letsFn :: NcgFunction
letsFn =
  NcgFunction { ncgFuncName = "ncg_lets3", ncgFuncArgs = ["x", "y"]
              , ncgFuncBody =
                  NcgLet "a1" (NcgArith NcgAdd (p "x") (c 1))
                    (NcgLet "a2" (NcgArith NcgAdd (p "a1") (c 1))
                       (NcgLet "a3" (NcgArith NcgAnd (p "a2") (c 255))
                          (NcgArith NcgAdd
                             (NcgCall "ncg_callee2" [p "a3", p "y"])
                             (c 1000)))) }

oneLetFn :: NcgFunction
oneLetFn =
  NcgFunction { ncgFuncName = "ncg_lets1", ncgFuncArgs = ["x"]
              , ncgFuncBody =
                  NcgLet "a1" (NcgArith NcgAdd (p "x") (c 1)) (p "a1") }

allFns :: [NcgFunction]
allFns =
  [ addFn, subFn
  , binFn "ncg_and2" NcgAnd, binFn "ncg_or2" NcgOr
  , binFn "ncg_xor2" NcgXor, binFn "ncg_shl2" NcgShl
  , binFn "ncg_shr2" NcgShr, binFn "ncg_sar2" NcgSar
  , cmpFn "ncg_eq2" NcgCEq, cmpFn "ncg_ne2" NcgCNe
  , cmpFn "ncg_lt2" NcgCLt, cmpFn "ncg_le2" NcgCLe
  , cmpFn "ncg_gt2" NcgCGt, cmpFn "ncg_ge2" NcgCGe
  , cmpFn "ncg_ult2" NcgCULT, cmpFn "ncg_ule2" NcgCULE
  , cmpFn "ncg_ugt2" NcgCUGT, cmpFn "ncg_uge2" NcgCUGE
  , condCmpFn, switchFn, switchBigFn, mixFn
  , calleeFn, letsFn, oneLetFn
  ]

deepCompare :: Int -> NcgExpr
deepCompare 0 = c 1
deepCompare n = NcgCompare NcgCLt (deepCompare (n - 1)) (c 1)

manyCases :: [(Integer, NcgExpr)]
manyCases = [(toInteger i, c (toInteger i)) | i <- [0 .. 80 :: Int]]

expectRefusal :: String -> Either String a -> IO ()
expectRefusal name result = case result of
  Left err
    | "refus" `substring` map lowerAscii err -> putStrLn ("REFUSE-OK " ++ name)
    | otherwise -> do
        hPutStrLn stderr ("REFUSAL-WITHOUT-REFUS " ++ name ++ ": " ++ err)
        exitFailure
  Right _ -> do
    hPutStrLn stderr ("UNEXPECTED-OK " ++ name)
    exitFailure

lowerAscii :: Char -> Char
lowerAscii ch
  | ch >= 'A' && ch <= 'Z' = toEnum (fromEnum ch + 32)
  | otherwise = ch

substring :: String -> String -> Bool
substring [] _ = True
substring _ [] = False
substring needle hay@(_h : t)
  | isPrefix needle hay = True
  | otherwise = substring needle t

isPrefix :: String -> String -> Bool
isPrefix [] _ = True
isPrefix _ [] = False
isPrefix (a : as) (b : bs) = a == b && isPrefix as bs

probe :: String -> IO ()
probe name = case name of
  "dup-switch-case" ->
    expectRefusal name
      (emitNcgAssembly "x86_64-unknown-linux"
         [switchFn { ncgFuncBody =
             NcgSwitch (p "v") [(1, c 1), (1, c 2)] (c 3) }])
  "empty-switch" ->
    expectRefusal name
      (emitNcgAssembly "x86_64-unknown-linux"
         [switchFn { ncgFuncBody = NcgSwitch (p "v") [] (c 3) }])
  "big-switch-case" ->
    expectRefusal name
      (emitNcgAssembly "aarch64-apple-darwin"
         [switchFn { ncgFuncBody =
             NcgSwitch (p "v") [(1180591620717411303424, c 1)] (c 3) }])
  "many-switch-cases" ->
    expectRefusal name
      (emitNcgAssembly "x86_64-unknown-linux"
         [switchFn { ncgFuncBody = NcgSwitch (p "v") manyCases (c 3) }])
  "unbound-compare" ->
    expectRefusal name
      (emitNcgAssembly "x86_64-unknown-linux"
         [addFn { ncgFuncBody = NcgCompare NcgCLt (p "ghost") (c 1) }])
  "unbound-condcmp" ->
    expectRefusal name
      (emitNcgAssembly "aarch64-apple-darwin"
         [addFn { ncgFuncBody =
             NcgCondCmp NcgCGt (c 1) (p "ghost") (c 1) (c 0) }])
  "unbound-switch" ->
    expectRefusal name
      (emitNcgAssembly "x86_64-unknown-linux"
         [addFn { ncgFuncBody =
             NcgSwitch (p "ghost") [(0, c 1)] (c 0) }])
  "deep-compare" ->
    expectRefusal name
      (emitNcgAssembly "x86_64-unknown-linux"
         [addFn { ncgFuncBody = deepCompare 300 }])
  "big-compare-const" ->
    expectRefusal name
      (emitNcgAssembly "aarch64-apple-darwin"
         [addFn { ncgFuncBody =
             NcgCompare NcgCEq (c (-9223372036854775809)) (c 1) }])
  other -> do
    hPutStrLn stderr ("unknown probe: " ++ other)
    exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--emit", triple, out] -> case emitNcgAssembly triple allFns of
      Left err -> do
        hPutStrLn stderr ("EMIT-FAILED: " ++ err)
        exitFailure
      Right text -> writeFile out text
    ["--emit-one", triple, out] -> case emitNcgAssembly triple [addFn] of
      Left err -> do
        hPutStrLn stderr ("EMIT-FAILED: " ++ err)
        exitFailure
      Right text -> writeFile out text
    ["--probe", name] -> probe name
    ["--frame-bytes"] ->
      mapM_ (\n -> putStrLn (show n ++ "=" ++ show (ncgFrameBytes n)))
        [0, 1, 2, 3, 4, 5]
    _ -> do
      hPutStrLn stderr "usage: driver (--emit|--emit-one) <triple> <out> | --probe <name> | --frame-bytes"
      exitFailure
"""

HARNESS_C = r"""
#include <stdio.h>
extern long ncg_add2(long, long), ncg_sub2(long, long);
extern long ncg_and2(long, long), ncg_or2(long, long), ncg_xor2(long, long);
extern long ncg_shl2(long, long), ncg_shr2(long, long), ncg_sar2(long, long);
extern long ncg_eq2(long, long), ncg_ne2(long, long), ncg_lt2(long, long);
extern long ncg_le2(long, long), ncg_gt2(long, long), ncg_ge2(long, long);
extern long ncg_ult2(long, long), ncg_ule2(long, long);
extern long ncg_ugt2(long, long), ncg_uge2(long, long);
extern long ncg_clamp(long), ncg_switch3(long), ncg_switch_big(long);
extern long ncg_mix(long, long), ncg_callee2(long, long);
extern long ncg_lets3(long, long), ncg_lets1(long);
static int fails = 0;
static void chk(const char *n, long got, long want) {
  if (got != want) { printf("%s got %ld want %ld\n", n, got, want); fails++; }
}
int main(void) {
  chk("sub", ncg_sub2(10, 3), 7);
  chk("sub-neg", ncg_sub2(3, 10), -7);
  chk("and", ncg_and2(240, 60), 48);
  chk("or", ncg_or2(240, 60), 252);
  chk("xor", ncg_xor2(240, 60), 204);
  chk("shl", ncg_shl2(3, 4), 48);
  chk("shl64mask", ncg_shl2(5, 64), 5);
  chk("shr", ncg_shr2(256, 2), 64);
  chk("shr-order", ncg_shr2(2, 1), 1);
  chk("sar", ncg_sar2(-256, 2), -64);
  chk("sar65mask", ncg_sar2(-256, 65), -128);
  chk("eq-t", ncg_eq2(7, 7), 1); chk("eq-f", ncg_eq2(7, 8), 0);
  chk("ne-t", ncg_ne2(7, 8), 1); chk("ne-f", ncg_ne2(7, 7), 0);
  chk("lt-sign", ncg_lt2(-1, 1), 1); chk("lt-f", ncg_lt2(1, -1), 0);
  chk("le-eq", ncg_le2(2, 2), 1); chk("le-f", ncg_le2(3, 2), 0);
  chk("gt", ncg_gt2(3, 2), 1); chk("gt-f", ncg_gt2(2, 3), 0);
  chk("ge-eq", ncg_ge2(2, 2), 1); chk("ge-f", ncg_ge2(1, 2), 0);
  chk("ult-neg", ncg_ult2(-1, 1), 0); chk("ult-t", ncg_ult2(1, 2), 1);
  chk("ule-eq", ncg_ule2(2, 2), 1); chk("ule-neg", ncg_ule2(-1, -1), 1);
  chk("ugt", ncg_ugt2(-1, 1), 1); chk("ugt-f", ncg_ugt2(1, -1), 0);
  chk("uge-eq", ncg_uge2(2, 2), 1); chk("uge-f", ncg_uge2(0, 1), 0);
  chk("clamp-lo", ncg_clamp(-5), 0); chk("clamp-mid", ncg_clamp(7), 7);
  chk("clamp-hi", ncg_clamp(42), 10); chk("clamp-edge", ncg_clamp(10), 10);
  chk("sw0", ncg_switch3(0), 10); chk("sw1", ncg_switch3(1), 11);
  chk("sw2", ncg_switch3(2), 12); chk("sw-def", ncg_switch3(9), 99);
  chk("sw-neg-def", ncg_switch3(-1), 99);
  chk("swbig", ncg_switch_big(5000000000L), 7);
  chk("swneg", ncg_switch_big(-42), 8);
  chk("swbig-def", ncg_switch_big(41), 9);
  chk("mix", ncg_mix(240, 60), 48);
  chk("lets1", ncg_lets1(41), 42);
  chk("lets3", ncg_lets3(10, 3), 1009);
  if (fails == 0) printf("HARNESS-ALL-OK\n");
  return fails;
}
"""

ALL_SYMBOLS = [
    "ncg_add2", "ncg_sub2", "ncg_and2", "ncg_or2", "ncg_xor2",
    "ncg_shl2", "ncg_shr2", "ncg_sar2", "ncg_eq2", "ncg_ne2",
    "ncg_lt2", "ncg_le2", "ncg_gt2", "ncg_ge2", "ncg_ult2",
    "ncg_ule2", "ncg_ugt2", "ncg_uge2", "ncg_clamp", "ncg_switch3",
    "ncg_switch_big", "ncg_mix", "ncg_callee2", "ncg_lets3",
    "ncg_lets1",
]


def ghc_binary() -> str:
    found = shutil.which("ghc")
    if found is not None:
        return found
    fallback = Path.home() / ".ghcup" / "bin" / "ghc"
    if fallback.exists():
        return str(fallback)
    raise unittest.SkipTest("no GHC on PATH")


def clang_binary() -> str:
    found = shutil.which("clang")
    if found is None:
        raise unittest.SkipTest("no clang on PATH")
    return found


def build_driver(tmp: Path) -> Path:
    driver = tmp / "W261Driver.hs"
    driver.write_text(DRIVER_HS)
    binary = tmp / "w261-driver"
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = [
        ghc_binary(), "--make", *STRICT_FLAGS,
        "-hide-all-packages", "-package", "base",
        "-i" + str(BACKEND_SRC),
        "-outputdir", str(objdir), str(driver), "-o", str(binary),
    ]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "strict -Wall -Werror driver build failed:\n%s\n%s"
            % (proc.stdout, proc.stderr)
        )
    return binary


def run_ok(cmd: list[str]) -> subprocess.CompletedProcess[str]:
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=180)
    if proc.returncode != 0:
        raise AssertionError("command failed %r:\n%s\n%s"
                             % (cmd, proc.stdout, proc.stderr))
    return proc


class MbW261NcgAbiBranchTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="mb-w261-ncg-triad-"))
        cls.driver = build_driver(cls.tmp)
        cls.clang = clang_binary()
        cls.x86_s = cls.tmp / "w261-x86.s"
        cls.arm_s = cls.tmp / "w261-arm.s"
        for triple, out in ((X86_TRIPLE, cls.x86_s), (ARM_TRIPLE, cls.arm_s)):
            run_ok([str(cls.driver), "--emit", triple, str(out)])
        cls.x86_o = cls.tmp / "w261-x86.o"
        cls.arm_o = cls.tmp / "w261-arm.o"
        run_ok([cls.clang, "--target=" + X86_TRIPLE, "-c",
                str(cls.x86_s), "-o", str(cls.x86_o)])
        run_ok([cls.clang, "-arch", "arm64", "-c",
                str(cls.arm_s), "-o", str(cls.arm_o)])

    def emit_one(self, triple: str, name: str) -> str:
        out = self.tmp / name
        run_ok([str(self.driver), "--emit-one", triple, str(out)])
        return out.read_text()

    # -- regression ---------------------------------------------------------

    def test_regression_x86_add2_golden_unchanged(self) -> None:
        self.assertEqual(self.emit_one(X86_TRIPLE, "add2-x86.s"),
                         EXPECTED_X86_ADD2)

    def test_regression_arm_add2_golden_unchanged(self) -> None:
        self.assertEqual(self.emit_one(ARM_TRIPLE, "add2-arm.s"),
                         EXPECTED_ARM_ADD2)

    def test_regression_deterministic_emission(self) -> None:
        for triple in (X86_TRIPLE, ARM_TRIPLE):
            outs = [self.tmp / ("det-%s-%d.s" % (triple[:3], i))
                    for i in (1, 2)]
            for out in outs:
                run_ok([str(self.driver), "--emit", triple, str(out)])
            self.assertEqual(outs[0].read_bytes(), outs[1].read_bytes())

    def test_regression_frame_bytes_table(self) -> None:
        proc = run_ok([str(self.driver), "--frame-bytes"])
        self.assertEqual(
            proc.stdout,
            "0=0\n1=16\n2=16\n3=32\n4=32\n5=48\n",
        )

    # -- positive (+): real toolchain verification --------------------------

    def test_positive_frame_alignment_in_asm(self) -> None:
        x86 = self.x86_s.read_text()
        arm = self.arm_s.read_text()
        # 1 let -> 16-byte reserve; 3 lets -> 24 bytes -> 32-byte reserve.
        self.assertIn("subq $16, %rsp", x86)
        self.assertIn("subq $32, %rsp", x86)
        self.assertIn("sub sp, sp, #16", arm)
        self.assertIn("sub sp, sp, #32", arm)

    def test_positive_new_mnemonics_x86(self) -> None:
        text = self.x86_s.read_text()
        for frag in ("andq", "orq", "xorq", "shlq", "shrq", "sarq",
                     "cmpq", "setl", "setb", "movabs $5000000000"):
            self.assertIn(frag, text, frag)
        # Switch dispatch and cond-cmp branches exist as jumps.
        self.assertIn(".Lncg_case_", text)
        self.assertIn(".Lncg_then_", text)
        self.assertIn("je", text)

    def test_positive_new_mnemonics_arm(self) -> None:
        text = self.arm_s.read_text()
        for frag in ("and x9", "orr x9", "eor x9", "lsl x9", "lsr x9",
                     "asr x9", "cmp x9", "cset x9", ".Lncg_case_",
                     ".Lncg_then_", "b.eq", "b.lt"):
            self.assertIn(frag, text, frag)

    def test_positive_elf_object_via_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        proc = run_ok([readobj, "-h", str(self.x86_o)])
        self.assertIn("elf64-x86-64", proc.stdout)
        self.assertIn("Arch: x86_64", proc.stdout)

    def test_positive_macho_object_via_llvm_readobj(self) -> None:
        readobj = shutil.which("llvm-readobj")
        if readobj is None:
            self.skipTest("no llvm-readobj on PATH")
        proc = run_ok([readobj, "-h", str(self.arm_o)])
        self.assertIn("Mach-O", proc.stdout)
        self.assertIn("arm64", proc.stdout)

    def test_positive_objdump_symbols_and_mnemonics(self) -> None:
        objdump = shutil.which("llvm-objdump")
        if objdump is None:
            self.skipTest("no llvm-objdump on PATH")
        proc = run_ok([objdump, "-t", str(self.x86_o)])
        for sym in ALL_SYMBOLS:
            self.assertIn(sym, proc.stdout)
        proc = run_ok([objdump, "-d", str(self.x86_o)])
        for mnem in ("and", "or", "xor", "shl", "shr", "sar",
                     "cmp", "set", "ret"):
            self.assertIn(mnem, proc.stdout)
        proc = run_ok([objdump, "-t", str(self.arm_o)])
        for sym in ALL_SYMBOLS:
            self.assertIn("_" + sym, proc.stdout)
        proc = run_ok([objdump, "-d", str(self.arm_o)])
        for mnem in ("and", "orr", "eor", "lsl", "lsr", "asr",
                     "cmp", "cset", "ret"):
            self.assertIn(mnem, proc.stdout)

    def test_positive_macho_executes(self) -> None:
        if platform.system() != "Darwin" or platform.machine() != "arm64":
            self.skipTest("Mach-O execution needs an arm64 Darwin host")
        harness_c = self.tmp / "harness.c"
        harness_c.write_text(HARNESS_C)
        harness = self.tmp / "harness"
        run_ok([self.clang, "-arch", "arm64", str(harness_c),
                str(self.arm_o), "-o", str(harness)])
        proc = run_ok([str(harness)])
        self.assertIn("HARNESS-ALL-OK", proc.stdout)

    def test_positive_x86_executes_on_x86_host(self) -> None:
        if platform.machine() not in ("x86_64", "AMD64"):
            self.skipTest("x86 ELF execution needs an x86_64 host")
        harness_c = self.tmp / "harness-x86.c"
        harness_c.write_text(HARNESS_C)
        harness = self.tmp / "harness-x86"
        run_ok([self.clang, "--target=" + X86_TRIPLE, str(harness_c),
                str(self.x86_o), "-o", str(harness)])
        proc = run_ok([str(harness)])
        self.assertIn("HARNESS-ALL-OK", proc.stdout)

    # -- negative (-): fail closed ------------------------------------------

    def test_negative_refusals(self) -> None:
        for name in NEGATIVE_PROBES:
            with self.subTest(probe=name):
                proc = subprocess.run(
                    [str(self.driver), "--probe", name],
                    capture_output=True, text=True, timeout=60)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("REFUSE-OK " + name, proc.stdout)

    def test_negative_refusal_emits_no_file(self) -> None:
        out = self.tmp / "should-not-exist.s"
        proc = subprocess.run(
            [str(self.driver), "--emit", "mips-unknown-elf", str(out)],
            capture_output=True, text=True, timeout=60)
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("refus", proc.stderr.lower())
        self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()


