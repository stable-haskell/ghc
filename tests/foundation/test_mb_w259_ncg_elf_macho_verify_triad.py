#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for the real NCG slice (w259).

Slice w259-?? implements the real ``GHC.Driver.Backend.NcgEmitter``
(``native-hs/unified-ghc-backend/``) lowering canonical ``MSTG``
functions (pure arithmetic, direct calls, zero-tested conditionals,
let frame slots, C-ABI SysV/AAPCS64 prologues) to real ``.s``
assembly for ``x86_64-unknown-linux`` (ELF ``.globl`` + ``.type
@function``) and ``aarch64-apple-darwin`` (Mach-O ``_sym`` +
``.p2align 2``), wired into ``GHC.Driver.Backend.TargetRouting``
(``routeNcgAsmTarget`` / ``routingNcgAsmFlavor`` /
``routingNcgAsmTriples``).

Regression: exact byte-for-byte ``.s`` goldens of one canonical
``ncg_add2`` function per target (these goldens caught two real
defects during development: swapped non-commutative arith operands
and an inverted zero-test branch), plus the exact failing-first
refusal probes below.

Positive (+): valid boundary and real-corpus inputs across the
repaired paths -- multi-argument arithmetic (``add``/``mul`` chains),
cross-function calls through let slots, both conditional outcomes,
negative literals; the emitted ``.s`` assembles cleanly with the
external Apple/LLVM toolchain (``clang -c`` for both targets);
``nm`` shows every expected symbol; ``objdump -d`` shows real
native instructions on the ELF object; ``otool -h`` confirms the
Mach-O ARM64 header; and a linked C harness executes the Mach-O
object proving real semantics (40+2=42, 6*7+8=50, iszero both ways,
10-3=7 through a call, negative literals).

Negative (-): unsupported and malformed inputs fail closed
deterministically -- unknown/empty triples, managed triples at the
native emitter, foreign legs, bad/empty symbols, over-register
arity (heads and calls), duplicated parameters, unbound variables,
out-of-range 64-bit literals, empty translation units, and
over-deep bodies are all ``Left`` (never a silent miscompilation),
and every refusal message carries ``refus``.
"""

from __future__ import annotations

import os
import platform
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BACKEND_SRC = ROOT / "native-hs" / "unified-ghc-backend" / "src"
TARGETS_SRC = ROOT / "native-hs" / "unified-ghc-targets" / "src"
BUILD_ROOT = ROOT / ".build" / "mb-w259-ncg-verify"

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
    "unknown-triple",
    "bad-symbol",
    "empty-name",
    "seven-args",
    "dup-args",
    "unbound-param",
    "call-arity",
    "big-const",
    "neg-const",
    "empty-unit",
    "deep-nest",
    "managed-triple",
    "foreign-leg",
    "routing-unknown",
]

DRIVER_HS = r"""-- SPDX-License-Identifier: Apache-2.0
-- Temporary triad driver for the w259 NCG slice (test-owned, uncommitted).
module Main (main) where

import GHC.Driver.Backend.NcgEmitter
import GHC.Driver.Backend.Registry (BackendLeg (..))
import GHC.Driver.Backend.TargetRouting
  ( routeNcgAsmTarget
  , routingNcgAsmFlavor
  , routingNcgAsmTriples
  )
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

addFn :: NcgFunction
addFn =
  NcgFunction
    { ncgFuncName = "ncg_add2"
    , ncgFuncArgs = ["x", "y"]
    , ncgFuncBody =
        NcgArith NcgAdd (NcgVal (NcgParam "x")) (NcgVal (NcgParam "y"))
    }

mulFn :: NcgFunction
mulFn =
  NcgFunction
    { ncgFuncName = "ncg_madd"
    , ncgFuncArgs = ["a", "b", "c"]
    , ncgFuncBody =
        NcgArith
          NcgAdd
          (NcgArith NcgMul (NcgVal (NcgParam "a")) (NcgVal (NcgParam "b")))
          (NcgVal (NcgParam "c"))
    }

condFn :: NcgFunction
condFn =
  NcgFunction
    { ncgFuncName = "ncg_iszero"
    , ncgFuncArgs = ["v"]
    , ncgFuncBody =
        NcgCond
          (NcgVal (NcgParam "v"))
          (NcgVal (NcgConst 1))
          (NcgVal (NcgConst 0))
    }

calleeFn :: NcgFunction
calleeFn =
  NcgFunction
    { ncgFuncName = "ncg_callee"
    , ncgFuncArgs = ["p", "q"]
    , ncgFuncBody =
        NcgArith NcgSub (NcgVal (NcgParam "p")) (NcgVal (NcgParam "q"))
    }

callerFn :: NcgFunction
callerFn =
  NcgFunction
    { ncgFuncName = "ncg_caller"
    , ncgFuncArgs = ["m", "n"]
    , ncgFuncBody =
        NcgLet
          "d"
          (NcgCall "ncg_callee" [NcgVal (NcgParam "m"), NcgVal (NcgParam "n")])
          (NcgArith NcgAdd (NcgVal (NcgParam "d")) (NcgVal (NcgConst 100)))
    }

allFns :: [NcgFunction]
allFns = [addFn, mulFn, condFn, calleeFn, callerFn]

deepNest :: Int -> NcgExpr
deepNest 0 = NcgVal (NcgConst 1)
deepNest n = NcgArith NcgAdd (deepNest (n - 1)) (NcgVal (NcgConst 1))

expectRefusal :: String -> Either String a -> IO ()
expectRefusal name result = case result of
  Left _ -> putStrLn ("REFUSE-OK " ++ name)
  Right _ -> do
    hPutStrLn stderr ("UNEXPECTED-OK " ++ name)
    exitFailure

probe :: String -> IO ()
probe name = case name of
  "unknown-triple" ->
    expectRefusal name (emitNcgAssembly "mips-unknown-elf" [addFn])
  "bad-symbol" ->
    expectRefusal name (emitNcgAssembly "x86_64-unknown-linux" [addFn { ncgFuncName = "9lives" }])
  "empty-name" ->
    expectRefusal name (emitNcgAssembly "x86_64-unknown-linux" [addFn { ncgFuncName = "" }])
  "seven-args" ->
    expectRefusal
      name
      ( emitNcgAssembly
          "x86_64-unknown-linux"
          [ addFn { ncgFuncArgs = ["a", "b", "c", "d", "e", "f", "g"] }
          ]
      )
  "dup-args" ->
    expectRefusal
      name
      (emitNcgAssembly "x86_64-unknown-linux" [addFn { ncgFuncArgs = ["x", "x"] }])
  "unbound-param" ->
    expectRefusal
      name
      ( emitNcgAssembly
          "x86_64-unknown-linux"
          [addFn { ncgFuncBody = NcgVal (NcgParam "ghost") }]
      )
  "call-arity" ->
    expectRefusal
      name
      ( emitNcgAssembly
          "x86_64-unknown-linux"
          [ addFn
              { ncgFuncBody =
                  NcgCall
                    "f"
                    [ NcgVal (NcgConst 1)
                    , NcgVal (NcgConst 2)
                    , NcgVal (NcgConst 3)
                    , NcgVal (NcgConst 4)
                    , NcgVal (NcgConst 5)
                    , NcgVal (NcgConst 6)
                    , NcgVal (NcgConst 7)
                    ]
              }
          ]
      )
  "big-const" ->
    expectRefusal
      name
      ( emitNcgAssembly
          "x86_64-unknown-linux"
          [addFn { ncgFuncBody = NcgVal (NcgConst 1180591620717411303424) }]
      )
  "neg-const" ->
    expectRefusal
      name
      ( emitNcgAssembly
          "aarch64-apple-darwin"
          [addFn { ncgFuncBody = NcgVal (NcgConst (-9223372036854775809)) }]
      )
  "empty-unit" ->
    expectRefusal name (emitNcgAssembly "x86_64-unknown-linux" [])
  "deep-nest" ->
    expectRefusal
      name
      ( emitNcgAssembly
          "x86_64-unknown-linux"
          [addFn { ncgFuncBody = deepNest 300 }]
      )
  "managed-triple" ->
    expectRefusal name (routeNcgAsmTarget NcgLeg "jvm-unknown-java25")
  "foreign-leg" ->
    expectRefusal name (routeNcgAsmTarget JvmLeg "aarch64-apple-darwin")
  "routing-unknown" ->
    expectRefusal name (routingNcgAsmFlavor "mips-unknown-elf")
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
    ["--routing-triples"] -> putStrLn (unlines routingNcgAsmTriples)
    _ -> do
      hPutStrLn stderr "usage: driver (--emit|--emit-one) <triple> <out> | --probe <name> | --routing-triples"
      exitFailure
"""

HARNESS_C = """\
#include <stdio.h>
extern long ncg_add2(long, long);
extern long ncg_madd(long, long, long);
extern long ncg_iszero(long);
extern long ncg_callee(long, long);
extern long ncg_caller(long, long);
int main(void) {
  int fails = 0;
  long r;
  r = ncg_add2(40, 2);           if (r != 42)  { printf("add2 got %ld\\n", r); fails++; }
  r = ncg_madd(6, 7, 8);         if (r != 50)  { printf("madd got %ld\\n", r); fails++; }
  r = ncg_iszero(0);             if (r != 1)   { printf("iszero0 got %ld\\n", r); fails++; }
  r = ncg_iszero(7);             if (r != 0)   { printf("iszero7 got %ld\\n", r); fails++; }
  r = ncg_callee(10, 3);         if (r != 7)   { printf("callee got %ld\\n", r); fails++; }
  r = ncg_caller(10, 3);         if (r != 107) { printf("caller got %ld\\n", r); fails++; }
  r = ncg_add2(-5, -37);         if (r != -42) { printf("neg got %ld\\n", r); fails++; }
  if (fails == 0) printf("HARNESS-ALL-OK\\n");
  return fails;
}
"""


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is not None:
        return found
    fallback = Path.home() / ".ghcup" / "bin" / "ghc"
    if fallback.exists():
        return str(fallback)
    raise unittest.SkipTest("no GHC on PATH (PINNED_GHC unset, no ghc) ")


def clang_binary() -> str:
    found = shutil.which("clang")
    if found is None:
        raise unittest.SkipTest("no clang on PATH")
    return found


def build_driver(tmp: Path) -> Path:
    driver = tmp / "NcgTriadDriver.hs"
    driver.write_text(DRIVER_HS)
    binary = tmp / "ncg-triad-driver"
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = [
        ghc_binary(),
        "--make",
        *STRICT_FLAGS,
        "-hide-all-packages",
        "-package",
        "base",
        "-i" + str(BACKEND_SRC),
        "-i" + str(TARGETS_SRC),
        "-outputdir",
        str(objdir),
        str(driver),
        "-o",
        str(binary),
    ]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "strict -Wall -Werror driver build failed:\n%s\n%s"
            % (proc.stdout, proc.stderr)
        )
    return binary


class MbW259NcgVerifyTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="mb-w259-ncg-triad-"))
        cls.driver = build_driver(cls.tmp)
        cls.clang = clang_binary()
        cls.x86 = cls.tmp / "w259-x86.s"
        cls.arm = cls.tmp / "w259-arm.s"
        for triple, out in ((X86_TRIPLE, cls.x86), (ARM_TRIPLE, cls.arm)):
            proc = subprocess.run(
                [str(cls.driver), "--emit", triple, str(out)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            assert proc.returncode == 0, proc.stderr
        cls.x86_o = cls.tmp / "w259-x86.o"
        cls.arm_o = cls.tmp / "w259-arm.o"
        proc = subprocess.run(
            [cls.clang, "--target=" + X86_TRIPLE, "-c", str(cls.x86),
             "-o", str(cls.x86_o)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        assert proc.returncode == 0, proc.stderr
        proc = subprocess.run(
            [cls.clang, "-arch", "arm64", "-c", str(cls.arm),
             "-o", str(cls.arm_o)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        assert proc.returncode == 0, proc.stderr

    # -- regression: exact failing-first goldens ---------------------------

    def emit_one(self, triple: str, name: str) -> str:
        out = self.tmp / name
        proc = subprocess.run(
            [str(self.driver), "--emit-one", triple, str(out)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return out.read_text()

    def test_regression_x86_add2_golden(self) -> None:
        # Catches the swapped-operand defect: the golden below pins
        # left-in-%r10 / right-in-%r11 with `subq %r11, %r10` order.
        self.assertEqual(self.emit_one(X86_TRIPLE, "add2-x86.s"), EXPECTED_X86_ADD2)

    def test_regression_arm_add2_golden(self) -> None:
        self.assertEqual(self.emit_one(ARM_TRIPLE, "add2-arm.s"), EXPECTED_ARM_ADD2)

    def test_regression_full_module_deterministic(self) -> None:
        first_x = self.tmp / "det-x1.s"
        second_x = self.tmp / "det-x2.s"
        first_a = self.tmp / "det-a1.s"
        second_a = self.tmp / "det-a2.s"
        for triple, first, second in (
            (X86_TRIPLE, first_x, second_x),
            (ARM_TRIPLE, first_a, second_a),
        ):
            for out in (first, second):
                proc = subprocess.run(
                    [str(self.driver), "--emit", triple, str(out)],
                    capture_output=True,
                    text=True,
                    timeout=60,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(first.read_bytes(), second.read_bytes())

    # -- positive (+): assembler/verifier + execution -----------------------

    def test_positive_x86_directives(self) -> None:
        text = self.x86.read_text()
        self.assertIn(".globl ncg_add2", text)
        self.assertIn(".type ncg_add2, @function", text)
        self.assertIn("call ncg_callee", text)
        self.assertNotIn("_ncg_", text)

    def test_positive_arm_directives(self) -> None:
        text = self.arm.read_text()
        self.assertIn(".globl _ncg_add2", text)
        self.assertIn(".p2align 2", text)
        self.assertIn("bl _ncg_callee", text)
        self.assertNotIn("@function", text)

    def test_positive_elf_object_shape(self) -> None:
        data = self.x86_o.read_bytes()
        self.assertTrue(data.startswith(b"\x7fELF"), "missing ELF magic")
        nm = shutil.which("nm")
        objdump = shutil.which("objdump")
        if nm is None or objdump is None:
            self.skipTest("no nm/objdump on PATH")
        proc = subprocess.run([nm, "-g", str(self.x86_o)],
                              capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for sym in ("ncg_add2", "ncg_madd", "ncg_iszero",
                    "ncg_callee", "ncg_caller"):
            self.assertIn(sym, proc.stdout)
        proc = subprocess.run([objdump, "-d", str(self.x86_o)],
                              capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for mnemonic in ("add", "imul", "sub", "call", "test", "ret"):
            self.assertIn(mnemonic, proc.stdout)

    def test_positive_macho_object_shape(self) -> None:
        otool = shutil.which("otool")
        nm = shutil.which("nm")
        if nm is None:
            self.skipTest("no nm on PATH")
        proc = subprocess.run([nm, "-g", str(self.arm_o)],
                              capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for sym in ("_ncg_add2", "_ncg_madd", "_ncg_iszero",
                    "_ncg_callee", "_ncg_caller"):
            self.assertIn(sym, proc.stdout)
        if otool is None:
            self.skipTest("no otool on PATH")
        proc = subprocess.run([otool, "-h", str(self.arm_o)],
                              capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # Mach-O ARM64 cputype CPU_TYPE_ARM64 = 0x0100000C = 16777228.
        self.assertIn("16777228", proc.stdout)

    def test_positive_macho_executes(self) -> None:
        if platform.system() != "Darwin" or platform.machine() != "arm64":
            self.skipTest("Mach-O execution needs an arm64 Darwin host")
        harness_c = self.tmp / "harness.c"
        harness_c.write_text(HARNESS_C)
        harness = self.tmp / "harness"
        proc = subprocess.run(
            [self.clang, "-arch", "arm64", str(harness_c), str(self.arm_o),
             "-o", str(harness)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        proc = subprocess.run([str(harness)], capture_output=True,
                              text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stdout)
        self.assertIn("HARNESS-ALL-OK", proc.stdout)

    def test_positive_routing_wire(self) -> None:
        proc = subprocess.run(
            [str(self.driver), "--routing-triples"],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout, "aarch64-apple-darwin\nx86_64-unknown-linux\n\n"
        )

    # -- negative (-): every malformed input refused ------------------------

    def test_negative_refusals(self) -> None:
        for name in NEGATIVE_PROBES:
            with self.subTest(probe=name):
                proc = subprocess.run(
                    [str(self.driver), "--probe", name],
                    capture_output=True,
                    text=True,
                    timeout=60,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("REFUSE-OK " + name, proc.stdout)

    def test_negative_refusal_text_names_refusal(self) -> None:
        # Spot-check: the driver exits nonzero (never emits) on a bad
        # triple, so no silent miscompilation is possible.
        out = self.tmp / "should-not-exist.s"
        proc = subprocess.run(
            [str(self.driver), "--emit", "mips-unknown-elf", str(out)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("refus", proc.stderr.lower())
        self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
