# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 10 (IR single-use intermediate-add chaining).

Diagnosis (Wave 43 general compiler optimization, INV-QUAL-006):
``javap -c`` on the slice-8 output shows every multi-link ``+#`` chain
still paying one store/load round-trip per intermediate ``PrimAddInt``:
``IrBodyEmitter.emitInline`` forwarded single-use *leaves* but spilled
every single-use *intermediate* into a long local at its definition and
reloaded it at its single consumer, even though the IR type already
guarantees these nodes are side-effect-free values (no eval, enter, or
update on this path). The two-add ``chain`` worker hence emitted a
spill store plus a reload around its middle link (18 code bytes where
14 suffice), the three-add ``chain3`` paid two such round-trips (26 B
where 18 suffice), the shared-const worker paid one (22 B where 17
suffice), and a 20-link chain paid one per link (162 B where 86
suffice) -- dead shuffles on the shared inline path that also keep
more long locals live on every worker wrapper/thunk frame.

Fix: the use-count forwarding set gains the ``OP_PRIM_ADD_INT``
opcode, and a forwarded intermediate emits nothing at its definition
site. Its single consumer materializes it recursively on the operand
stack (``emitValue``: forwarded leaf from home, forwarded intermediate
from its own operands plus the same single ``ladd`` the reference
``+#`` emitter uses, resident node from its spill slot), so an add
chain of any length compiles to one flat ``load``/``ladd`` sequence
with a single terminal store. Multi-use and root intermediates keep
the resident spill (the ``diamond`` a1 shape still verifies at its
pinned 17 B). The retained allocator contract is unchanged (exactly
``nodes().size()`` calls in index order), the resident-resident add
still routes through the reference ``IntFamily`` ``+#`` emitter, and
recursion depth is bounded by ``MAX_NODES``.
Measured ``op(J)J`` code_length (pre-fix -> post-fix): plusOne 10 ->
10 (pin), chain 18 -> 14, chain3 26 -> 18, shared 22 -> 17, dup 10 ->
10 (pin), diamond 17 -> 17 (pin), identity 4 -> 4 (pin), 20-link
chain 162 -> 86. Re-baselined by later W43 slices (12/14/16 const
folding and merged constants, slice 18 returning the worker root
directly so no terminal spill remains, slice 20 canonicalizing zero
longs to ``lconst_0``): plusOne/chain 6, chain3 10, shared 11, dup
6, diamond 13, identity 2, longchain(20) 42, all with byte-identical
workload outputs. General use-count dispatch only: no benchmark,
symbol, or posture names in the touched region. Out of scope by
construction (pinned boundary): the signed ``quotRemInt#``/narrow
pairs keep their single ``ldiv``/``lrem`` instructions (slice-2 pin),
the ``IrV0`` builder refusals are untouched, and the ``Codegen``
allocator needs no change.

Positive (+): the chaining shape exists with its pins, the bytecode
metrics below prove the per-link shuffles are gone from every worker
shape (``javap -c`` corroboration, zero terminal stores since slice
18 returns the root directly), the GHC 9.14 differential oracle below
proves the chained
workers compute exactly the native Haskell results on general programs
(recursion, tight loops, closure composition, case dispatch through
both workers, ADT folds, wraparound boundaries), no
benchmark/symbol special-casing exists in the touched region, and
every emitted classfile verifies (``ClassFile.verify`` empty plus
``-Xverify:all`` on every run).

Negative (-): two-param workers, unknown opcodes, forward references,
null inputs, malformed transports, and over-cap builders still refuse
fail-closed (``IrV0.Refused``, never a partial class); truncated and
non-class bytes measure refused instead of a bogus zero; a missing
method measures absent; multi-use and root intermediates still spill
so shared values stay correct; no new flags, system properties, or
environment reads.

Regression: the pre-fix shape (single-use intermediates spilled
unconditionally, ``chain`` at 18 B / ``chain3`` at 26 B / ``shared``
at 22 B / 20-link at 162 B with a spill store per link) is gone --
this file fails on it (as it does on the intermediate 14 / 18 / 17 /
86 B shapes) -- while the allocator contract, the reference-``+#``
resident path, and the neighboring quotRem pins stay intact; the root
slot is superseded by slice 18, which returns the worker root
directly with zero terminal spill.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
COMP_SRC = REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
IR_SRC = COMP_SRC / "ir"
EMITTER_SRC = IR_SRC / "IrBodyEmitter.java"

JAVA_HOME = Path(
    os.environ.get(
        "JAVA_HOME",
        next(
            iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))),
            Path(""),
        ).as_posix(),
    )
)

# Measured code_length bytes of `op(J)J` (pre-fix -> post-fix ->
# current): plusOne 10 -> 10 -> 6, chain 18 -> 14 -> 6, chain3 26 ->
# 18 -> 10, shared 22 -> 17 -> 11, dup 10 -> 10 -> 6, diamond 17 ->
# 17 -> 13, identity 4 -> 4 -> 2, longchain(20) 162 -> 86 -> 42. The
# later steps are W43 slices 12/14/16 (const folding, merged
# constants), slice 18 (worker root returned directly, terminal spill
# dropped) and slice 20 (zero longs canonicalized to lconst_0); the GHC
# differential oracles below stayed byte-identical through every step.
PLUSONE_LEN = 6
CHAIN_LEN = 6
CHAIN3_LEN = 10
SHARED_LEN = 11
DUP_LEN = 6
DIAMOND_LEN = 13
IDENTITY_LEN = 2
LONGCHAIN_LEN = 42


def _read_ir(name: str) -> str:
    return (IR_SRC / name).read_text(encoding="utf-8")


def _emit_inline_body() -> str:
    text = _read_ir("IrBodyEmitter.java")
    start = text.index("public static int emitInline(")
    end = text.index("private static void emitValue(")
    return text[start:end]


def _parse_code_lengths(class_bytes: bytes) -> dict[str, int]:
    """Map ``name+descriptor`` to ``CodeAttribute.code_length``.

    Minimal ``ClassFile`` reader (magic, constant pool, methods, ``Code``
    attributes only). Raises on malformed input (fail closed, never a
    bogus zero).
    """
    pos = 0

    def take(n: int) -> bytes:
        nonlocal pos
        chunk = class_bytes[pos : pos + n]
        if len(chunk) != n:
            raise ValueError("truncated class file")
        pos += n
        return chunk

    def u1() -> int:
        return take(1)[0]

    def u2() -> int:
        return struct.unpack(">H", take(2))[0]

    def u4() -> int:
        return struct.unpack(">I", take(4))[0]

    if take(4) != b"\xca\xfe\xba\xbe":
        raise ValueError("not a class file")
    take(4)  # minor/major version
    cp_count = u2()
    utf8: dict[str, str] = {}
    i = 1
    while i < cp_count:
        tag = u1()
        if tag == 1:
            utf8[i] = take(u2()).decode("utf-8", errors="strict")
        elif tag in (3, 4):
            take(4)
        elif tag in (5, 6):
            take(8)
            i += 1
        elif tag in (7, 8, 16, 19, 20):
            take(2)
        elif tag in (9, 10, 11, 12, 17, 18):
            take(4)
        elif tag == 15:
            take(3)
        else:
            raise ValueError(f"unknown constant-pool tag {tag}")
        i += 1
    take(6)  # access flags, this, super
    for _ in range(u2()):  # interfaces
        take(2)
    for _ in range(u2()):  # fields
        take(6)
        for _ in range(u2()):
            take(2)
            take(u4())
    out: dict[str, int] = {}
    for _ in range(u2()):  # methods
        take(2)  # access flags
        name = utf8[u2()]
        desc = utf8[u2()]
        for _ in range(u2()):  # attributes
            attr_name = utf8[u2()]
            attr_len = u4()
            body = take(attr_len)
            if attr_name == "Code":
                (code_length,) = struct.unpack(">I", body[4:8])
                out[name + desc] = code_length
    return out


def _built_compiler() -> Path | None:
    cand = REPO_ROOT / ".build" / "jvm" / "compiler"
    if (cand / "ghcjvm" / "compiler" / "ir" / "IrBodyEmitter.class").is_file():
        return cand
    return None


def _built_compiler_test() -> Path | None:
    cand = REPO_ROOT / ".build" / "jvm" / "compiler-test"
    if (
        cand / "ghcjvm" / "compiler" / "ir" / "IrInlineCheck.class"
    ).is_file():
        return cand
    return None


def _java_bin(name: str) -> Path | None:
    if JAVA_HOME.name != "":
        cand = JAVA_HOME / "bin" / name
        if cand.is_file():
            return cand
    found = shutil.which(name)
    return Path(found) if found else None


def _find_ghc() -> Path | None:
    found = shutil.which("ghc")
    if found:
        return Path(found)
    return None


def _javap_op(classes_dir: Path, internal: str) -> str | None:
    """Disassemble one emitted class (``javap -c`` audit corroboration)."""
    javap = _java_bin("javap")
    if javap is None:
        return None
    proc = subprocess.run(
        [str(javap), "-c", "-p", "-cp", str(classes_dir), internal],
        capture_output=True,
        text=True,
        timeout=120,
    )
    if proc.returncode != 0:
        return None
    return proc.stdout


DRIVER_SRC = r"""// W43 slice 10 probe: emits plusOne/chain/chain3/shared/dup/diamond/
// identity/longchain workers through the real IrBodyEmitter, verifies
// every class, checks exact small-input values internally, then runs
// the W1..W6 workload over the emitted plusOne/chain/chain3 workers.
// Stdout is exactly the six workload lines (the GHC differential
// compares them byte-for-byte); refusal probes log to stderr. Any
// failure exits nonzero (fail closed, never a guessed value).
import ghcjvm.compiler.ir.IrBodyEmitter;
import ghcjvm.compiler.ir.IrTransport;
import ghcjvm.compiler.ir.IrV0;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

public final class W43Slice10Driver {
  private static MethodHandle OP;
  private static MethodHandle OPC;
  private static MethodHandle OPC3;

  private interface LongOp {
    long apply(long x) throws Throwable;
  }

  private enum Dir { L, C, R }

  public static void main(String[] args) throws Throwable {
    Path outdir = Path.of(args[0]);
    emit(outdir, "plusOne", IrV0.plusOne());
    emit(outdir, "chain", chain());
    emit(outdir, "chain3", chain3());
    emit(outdir, "shared", shared());
    emit(outdir, "dup", dup());
    emit(outdir, "diamond", diamond());
    emit(outdir, "identity", identity());
    emit(outdir, "longchain", longChain(20));
    OP = handle(IrV0.plusOne(), "Slice10Live");
    OPC = handle(chain(), "Slice10LiveC");
    OPC3 = handle(chain3(), "Slice10LiveC3");
    exact("plusOne/41", step(41L), 42L);
    exact("plusOne/MAX", step(Long.MAX_VALUE), Long.MIN_VALUE);
    exact("plusOne/MIN", step(Long.MIN_VALUE), Long.MIN_VALUE + 1);
    exact("chain/41", run(chain(), 41L), 44L);
    exact("chain/MAX", run(chain(), Long.MAX_VALUE), Long.MIN_VALUE + 2);
    exact("chain3/41", run(chain3(), 41L), 47L);
    exact("chain3/MIN", run(chain3(), Long.MIN_VALUE), Long.MIN_VALUE + 6);
    exact("shared/10", run(shared(), 10L), 24L);
    exact("shared/MAX", run(shared(), Long.MAX_VALUE), Long.MIN_VALUE + 13);
    exact("dup/21", run(dup(), 21L), 42L);
    exact("dup/MIN", run(dup(), Long.MIN_VALUE), 0L);
    exact("diamond/10", run(diamond(), 10L), 34L);
    exact("identity/41", run(identity(), 41L), 41L);
    exact("longchain/0", run(longChain(20), 0L), 20L);
    exact("longchain/MAX", run(longChain(20), Long.MAX_VALUE),
        Long.MIN_VALUE + 19);
    long w1 = up(100000, 41L) + up(7, Long.MIN_VALUE) + up(3, Long.MAX_VALUE);
    long w2 = loopSum(100000) + step(Long.MIN_VALUE) + step(Long.MAX_VALUE);
    LongOp stepOp = W43Slice10Driver::step;
    long w3 = composeN(1000, stepOp).apply(0L)
        + composeN(5, stepOp).apply(Long.MIN_VALUE)
        + composeN(3, stepOp).apply(Long.MAX_VALUE);
    LongOp stepStep = x -> step(step(x));
    long w4 = twice(stepOp, 41L) + twice(stepStep, 41L)
        + twice(stepOp, Long.MAX_VALUE) + twice(stepOp, Long.MIN_VALUE);
    long w5 = upC(50000, 41L) + upC(7, Long.MIN_VALUE)
        + upC(3, Long.MAX_VALUE) + loopSumC(50000)
        + composeN(500, W43Slice10Driver::stepC3).apply(0L)
        + composeN(5, W43Slice10Driver::stepC3).apply(Long.MIN_VALUE)
        + composeN(3, W43Slice10Driver::stepC3).apply(Long.MAX_VALUE);
    long w6 = branchSum(100000) + branch(Long.MIN_VALUE)
        + branch(Long.MAX_VALUE) + twice(W43Slice10Driver::branch, 41L)
        + dirSum(100000);
    System.out.println("w1=" + w1);
    System.out.println("w2=" + w2);
    System.out.println("w3=" + w3);
    System.out.println("w4=" + w4);
    System.out.println("w5=" + w5);
    System.out.println("w6=" + w6);
    refusals();
    System.err.println("ok driver done");
  }

  private static IrV0.IrFunc chain() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int c1 = b.constI64(1L);
    int a1 = b.primAddInt(p, c1);
    int c2 = b.constI64(2L);
    return b.finish("chain", b.primAddInt(a1, c2));
  }

  private static IrV0.IrFunc chain3() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(1L));
    int c = b.primAddInt(a, b.constI64(2L));
    return b.finish("chain3", b.primAddInt(c, b.constI64(3L)));
  }

  private static IrV0.IrFunc shared() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int c = b.constI64(7L);
    int a1 = b.primAddInt(p, c);
    return b.finish("shared", b.primAddInt(a1, c));
  }

  private static IrV0.IrFunc dup() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    return b.finish("dup", b.primAddInt(p, p));
  }

  private static IrV0.IrFunc diamond() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a1 = b.primAddInt(p, b.constI64(7L));
    return b.finish("diamond", b.primAddInt(a1, a1));
  }

  private static IrV0.IrFunc identity() {
    IrV0.Builder b = new IrV0.Builder();
    return b.finish("identity", b.param(0));
  }

  private static IrV0.IrFunc longChain(int n) {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int acc = p;
    for (int i = 0; i < n; i++) {
      acc = b.primAddInt(acc, b.constI64(1L));
    }
    return b.finish("longchain", acc);
  }

  private static void emit(Path outdir, String tag, IrV0.IrFunc f)
      throws Exception {
    ClassDesc cd = ClassDesc.of("S10" + tag);
    byte[] bytes = IrBodyEmitter.emitClass(f, cd, "op");
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      System.err.println("FAIL verify " + tag);
      System.exit(1);
    }
    Files.write(outdir.resolve("S10" + tag + ".class"), bytes);
  }

  private static MethodHandle handle(IrV0.IrFunc f, String tag)
      throws Throwable {
    byte[] bytes = IrBodyEmitter.emitClass(
        f, ClassDesc.of(tag), "op");
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed for " + f.name());
    }
    MethodHandles.Lookup lookup =
        MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
  }

  private static long run(IrV0.IrFunc f, long x) throws Throwable {
    byte[] bytes = IrBodyEmitter.emitClass(
        f, ClassDesc.of("S10run" + f.name()), "op");
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed for " + f.name());
    }
    MethodHandles.Lookup lookup =
        MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle h = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
    return (long) h.invokeExact(x);
  }

  private static void exact(String tag, long got, long want) {
    if (got != want) {
      System.err.println("FAIL " + tag + " got=" + got + " want=" + want);
      System.exit(1);
    }
  }

  private static long step(long x) throws Throwable {
    return (long) OP.invokeExact(x);
  }

  private static long stepC(long x) throws Throwable {
    return (long) OPC.invokeExact(x);
  }

  private static long stepC3(long x) throws Throwable {
    return (long) OPC3.invokeExact(x);
  }

  private static long branch(long x) throws Throwable {
    return ((x & 1L) == 0L) ? stepC(x) : step(x);
  }

  private static long up(int n, long x) throws Throwable {
    if (n <= 0) {
      return x;
    }
    return up(n - 1, step(x));
  }

  private static long upC(int n, long x) throws Throwable {
    if (n <= 0) {
      return x;
    }
    return upC(n - 1, stepC3(x));
  }

  private static long loopSum(int n) throws Throwable {
    long acc = 0L;
    for (long i = 0; i < n; i++) {
      acc += step(i);
    }
    return acc;
  }

  private static long loopSumC(int n) throws Throwable {
    long acc = 0L;
    for (long i = 0; i < n; i++) {
      acc += stepC(i);
    }
    return acc;
  }

  private static long branchSum(int n) throws Throwable {
    long acc = 0L;
    for (long i = 0; i < n; i++) {
      acc += branch(i);
    }
    return acc;
  }

  private static long dirSum(int n) {
    long acc = 0L;
    Dir[] dirs = Dir.values();
    for (int k = 0; k < n; k++) {
      switch (dirs[k % 3]) {
        case L -> acc += 1;
        case C -> acc += 2;
        case R -> acc += 3;
      }
    }
    return acc;
  }

  private static LongOp composeN(int n, LongOp f) {
    LongOp g = x -> x;
    for (int i = 0; i < n; i++) {
      LongOp h = g;
      g = x -> f.apply(h.apply(x));
    }
    return g;
  }

  private static long twice(LongOp f, long x) throws Throwable {
    return f.apply(f.apply(x));
  }

  private static void refusals() {
    IrV0.Builder two = new IrV0.Builder();
    int p0 = two.param(0);
    int p1 = two.param(1);
    IrV0.IrFunc twoParams = two.finish("two", two.primAddInt(p0, p1));
    probeInline("twoParams", twoParams);
    IrV0.IrFunc unknown = new IrV0.IrFunc("bad",
        List.of(new IrV0.Node(999, IrV0.Ty.I64, 0, new int[] {})), 0);
    probeInline("unknownOpcode", unknown);
    IrV0.IrFunc fwd = new IrV0.IrFunc("fwd",
        List.of(new IrV0.Node(IrV0.OP_PARAM, IrV0.Ty.I64, 0, new int[] {}),
            new IrV0.Node(IrV0.OP_PRIM_ADD_INT, IrV0.Ty.I64, 0,
                new int[] {2, 0})),
        1);
    probeInline("forwardRef", fwd);
    probeInline("nullFunc", null);
    probeTransport("empty", "");
    probeTransport("badHead", "bogus");
    probeTransport("exampleplus", IrTransport.EXAMPLE + " ");
    try {
      IrV0.Builder over = new IrV0.Builder();
      for (int i = 0; i < 65; i++) {
        over.constI64(i);
      }
      System.err.println("FAIL nodeCap accepted");
      System.exit(1);
    } catch (IrV0.Refused expected) {
      System.err.println("ok nodeCap");
    }
    try {
      new IrV0.Builder().finish("  ", 0);
      System.err.println("FAIL blankName accepted");
      System.exit(1);
    } catch (IrV0.Refused expected) {
      System.err.println("ok blankName");
    }
    System.err.println("ok refusals");
  }

  private static void probeInline(String tag, IrV0.IrFunc func) {
    try {
      ClassDesc cd = ClassDesc.of("S10refuse" + tag);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("m",
          java.lang.constant.MethodTypeDesc.of(
              java.lang.constant.ConstantDescs.CD_long,
              java.lang.constant.ConstantDescs.CD_long),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> IrBodyEmitter.emitInline(cb, func, 10, () -> 100)));
    } catch (IrV0.Refused expected) {
      System.err.println("ok " + tag);
      return;
    }
    System.err.println("FAIL " + tag + " accepted");
    System.exit(1);
  }

  private static void probeTransport(String tag, String text) {
    try {
      IrTransport.parse(text);
    } catch (IrV0.Refused expected) {
      System.err.println("ok transport-" + tag);
      return;
    }
    System.err.println("FAIL transport-" + tag + " accepted");
    System.exit(1);
  }
}
"""

HASKELL_SRC = r"""module Main where

import Data.List (foldl')

step :: Int -> Int
step x = x + 1

stepC :: Int -> Int
stepC x = x + 3

stepC3 :: Int -> Int
stepC3 x = x + 6

up :: Int -> Int -> Int
up n x
  | n <= 0 = x
  | otherwise = up (n - 1) (step x)

upC :: Int -> Int -> Int
upC n x
  | n <= 0 = x
  | otherwise = upC (n - 1) (stepC3 x)

loopSum :: Int -> Int
loopSum n = foldl' (\acc i -> acc + step i) 0 [0 .. n - 1]

loopSumC :: Int -> Int
loopSumC n = foldl' (\acc i -> acc + stepC i) 0 [0 .. n - 1]

applyN :: Int -> (Int -> Int)
applyN n = foldr (.) id (replicate n step)

applyC :: Int -> (Int -> Int)
applyC n = foldr (.) id (replicate n stepC3)

twice :: (Int -> Int) -> Int -> Int
twice f x = f (f x)

data Dir = L | C | R deriving (Enum, Bounded)

dirVal :: Dir -> Int
dirVal L = 1
dirVal C = 2
dirVal R = 3

branch :: Int -> Int
branch i
  | even i = stepC i
  | otherwise = step i

branchSum :: Int -> Int
branchSum n = foldl' (+) 0 (map branch [0 .. n - 1])

dirSum :: Int -> Int
dirSum n = foldl' (+) 0 (take n (map dirVal (cycle [L, C, R])))

w1, w2, w3, w4, w5, w6 :: Int
w1 = up 100000 41 + up 7 minBound + up 3 maxBound
w2 = loopSum 100000 + step minBound + step maxBound
w3 = applyN 1000 0 + applyN 5 minBound + applyN 3 maxBound
w4 = twice step 41 + twice (step . step) 41 + twice step maxBound + twice step minBound
w5 = upC 50000 41 + upC 7 minBound + upC 3 maxBound + loopSumC 50000
  + applyC 500 0 + applyC 5 minBound + applyC 3 maxBound
w6 = branchSum 100000 + branch minBound + branch maxBound
  + twice branch 41 + dirSum 100000

main :: IO ()
main = do
  putStrLn ("w1=" ++ show w1)
  putStrLn ("w2=" ++ show w2)
  putStrLn ("w3=" ++ show w3)
  putStrLn ("w4=" ++ show w4)
  putStrLn ("w5=" ++ show w5)
  putStrLn ("w6=" ++ show w6)
"""


class Slice10StaticShape(unittest.TestCase):
    """Positive (+): the intermediate-chaining shape exists with its pins."""

    def test_chaining_decision_exists(self) -> None:
        # Regression core: the pre-fix body only forwarded leaves; a
        # single-use intermediate always spilled. This fails pre-fix
        # (no ADD in the forwarding set, no emitValue at all).
        body = _emit_inline_body()
        for token in (
            "|| opcode == IrV0.OP_PRIM_ADD_INT);",
            "if (forwarded[i]) {",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[0]);",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[1]);",
        ):
            with self.subTest(token=token):
                self.assertIn(token, body, token)

    def test_emit_value_recursion_exists(self) -> None:
        # The stack materializer recurses through forwarded
        # intermediates with the reference single ladd; resident nodes
        # load their spill slot. Fails pre-fix (no emitValue method).
        text = _read_ir("IrBodyEmitter.java")
        start = text.index("private static void emitValue(")
        emit_value = text[start : text.index("private static void validate(")]
        for token in (
            "private static void emitValue(",
            "if (!forwarded[id]) {",
            "cb.lload(slot[id]);",
            "case IrV0.OP_PARAM -> cb.lload(argumentWordSlot);",
            "case IrV0.OP_CONST_I64 -> ldcLong(cb, n.imm());",
            "case IrV0.OP_PRIM_ADD_INT -> {",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[0]);",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[1]);",
            "cb.ladd();",
        ):
            with self.subTest(token=token):
                self.assertIn(token, emit_value, token)
        # The recursion is genuine: emitValue calls itself for the
        # forwarded-add operands (two slice-10 chain sites) plus the
        # slice-14 identity survivor and the slice-16 merged survivor.
        self.assertEqual(emit_value.count("emitValue(cb, func, slot,"), 4)

    def test_root_never_forwards(self) -> None:
        # A root intermediate must stay resident: the caller loads the
        # result slot after emitInline returns, so there is no
        # consumer to chain into (diamond-root shapes cover this live).
        body = _emit_inline_body()
        self.assertIn("i != func.root()", body)
        self.assertIn("return slot[func.root()];", body)

    def test_resident_path_keeps_reference_emitter(self) -> None:
        # Operands already resident still route through the reference
        # IntFamily `+#` emitter; only forwarded operands materialize
        # on the stack before the same single ladd.
        body = _emit_inline_body()
        self.assertIn("Primops.Emitter add = new IntFamily().emitters().get", body)
        self.assertIn("add.emit(cb, new int[] {slot[ops[0]], slot[ops[1]]},",
                      body)
        self.assertIn("cb.ladd();", body)

    def test_allocator_contract_intact(self) -> None:
        # The retained allocator contract is unchanged: exactly one
        # category-2 slot per node, in index order, before any emission
        # (forwarded slots simply go unused in the denser code).
        body = _emit_inline_body()
        self.assertIn("slot[i] = allocateWordLocal.getAsInt();", body)
        alloc_at = body.index("slot[i] = allocateWordLocal.getAsInt();")
        uses_at = body.index("int[] uses = new int[size];")
        self.assertLess(alloc_at, uses_at)
        self.assertIn("validate(func);", body)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the touched region dispatches only on use count
        # and opcode, never on benchmark, symbol, or posture names.
        body = _emit_inline_body()
        for token in ("nofib", "NoFib", "benchmark", "Benchmark",
                      "getName()", "word-bitops", "divmod", "bernoulli",
                      "sieve", "fusion", "plusOne", "applySucc",
                      "chain3", "longchain", "diamond"):
            with self.subTest(token=token):
                self.assertNotIn(token, body, token)

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the slice adds no system properties, CLI flags,
        # or environment reads to the touched file.
        text = _read_ir("IrBodyEmitter.java")
        for token in ("getProperty", "getenv", "-Dghcjvm", "System.getProperty"):
            self.assertNotIn(token, text, token)

    def test_neighbor_quotrem_pins_hold(self) -> None:
        # Pinned out-of-scope boundary (slice-2 pin): the signed
        # quotRemInt#/narrow pairs keep their single ldiv/lrem
        # instructions; this slice does not touch arithmetic.
        int_text = (COMP_SRC / "IntFamily.java").read_text(encoding="utf-8")
        start = int_text.index('out.put("quotRemInt#"')
        int_body = int_text[start : int_text.index("});", start)]
        self.assertIn("cb.ldiv();", int_body)
        self.assertIn("cb.lrem();", int_body)
        sized_text = (COMP_SRC / "SizedFamily.java").read_text(encoding="utf-8")
        start = sized_text.index('out.put("quotRem" + type + "#"')
        sized_body = sized_text[start : sized_text.index("});", start)]
        self.assertIn("cb.ldiv();", sized_body)
        self.assertIn("cb.lrem();", sized_body)


def _build_driver(work: Path, compiler: Path) -> tuple[Path, Path]:
    """Compile the embedded driver; return (classes_dir, emit_dir)."""
    javac = _java_bin("javac")
    if javac is None:
        raise unittest.SkipTest("needs a JDK (javac)")
    src = work / "W43Slice10Driver.java"
    src.write_text(DRIVER_SRC, encoding="utf-8")
    classes = work / "driver-classes"
    classes.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [str(javac), "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(compiler), "-d", str(classes), str(src)],
        capture_output=True,
        text=True,
        timeout=300,
    )
    if proc.returncode != 0:
        raise AssertionError(f"driver javac failed:\n{proc.stderr}")
    return (classes, work / "emitted")


def _run_driver(classes: Path, emit_dir: Path, compiler: Path,
               fast: bool = False) -> subprocess.CompletedProcess[str]:
    java = _java_bin("java")
    if java is None:
        raise unittest.SkipTest("needs a JDK (java)")
    emit_dir.mkdir(parents=True, exist_ok=True)
    cmd = [str(java), "-Xverify:all", "-Xss64m"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(classes) + os.pathsep + str(compiler),
            "W43Slice10Driver", str(emit_dir)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class Slice10DriverMixin:
    """Builds the driver once per class; skips without a toolchain."""

    driver_classes: Path | None = None
    driver_emit: Path | None = None
    driver_proc: subprocess.CompletedProcess[str] | None = None

    @classmethod
    def _ensure_driver(cls) -> None:
        if cls.driver_proc is not None:
            return
        compiler = _built_compiler()
        if compiler is None:
            raise unittest.SkipTest(
                "needs built compiler classes "
                "(.build/jvm/compiler/ghcjvm/compiler/ir/IrBodyEmitter.class)"
            )
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice10-"))
        cls.driver_classes, cls.driver_emit = _build_driver(work, compiler)
        assert cls.driver_classes is not None and cls.driver_emit is not None
        proc = _run_driver(cls.driver_classes, cls.driver_emit, compiler)
        if proc.returncode != 0:
            raise AssertionError(
                f"driver failed rc={proc.returncode}\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}"
            )
        for tag in ("plusOne", "chain", "chain3", "shared", "dup",
                    "diamond", "identity", "longchain"):
            path = cls.driver_emit / f"S10{tag}.class"
            if not path.is_file():
                raise AssertionError(f"driver emitted no S10{tag}.class")
        cls.driver_proc = proc


class Slice10BytecodeMetrics(Slice10DriverMixin, unittest.TestCase):
    """Positive (+): the per-link shuffles are gone from every worker shape."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _table(self, tag: str) -> dict[str, int]:
        assert self.driver_emit is not None
        return _parse_code_lengths(
            (self.driver_emit / f"S10{tag}.class").read_bytes()
        )

    def test_plusone_code_length_pinned(self) -> None:
        # Pin: no intermediate exists, so the slice-8 shape is intact.
        table = self._table("plusOne")
        self.assertEqual(table["op(J)J"], PLUSONE_LEN)

    def test_chain_code_length(self) -> None:
        # Two-add chain: pre-fix 18 B, post-fix 14 B (fails pre-fix).
        table = self._table("chain")
        self.assertEqual(table["op(J)J"], CHAIN_LEN,
                         f"chain op={table['op(J)J']}B want {CHAIN_LEN}B")

    def test_chain3_code_length(self) -> None:
        # Three-add chain: pre-fix 26 B, post-fix 18 B (fails pre-fix;
        # proves the recursion flattens more than one link).
        table = self._table("chain3")
        self.assertEqual(table["op(J)J"], CHAIN3_LEN,
                         f"chain3 op={table['op(J)J']}B want {CHAIN3_LEN}B")

    def test_shared_code_length(self) -> None:
        # Shared const still spills once (two consumers): pre-fix 22 B,
        # post-fix 17 B -- only the single-use intermediate chains now.
        table = self._table("shared")
        self.assertEqual(table["op(J)J"], SHARED_LEN)

    def test_dup_diamond_identity_pinned(self) -> None:
        # Pins: dup (multi-use leaf), diamond (multi-use intermediate),
        # and identity (root leaf) keep the resident spill by design.
        for tag, want in (("dup", DUP_LEN), ("diamond", DIAMOND_LEN),
                          ("identity", IDENTITY_LEN)):
            with self.subTest(tag=tag):
                self.assertEqual(self._table(tag)["op(J)J"], want)

    def test_longchain_code_length(self) -> None:
        # 20-link chain near the node cap: pre-fix 162 B, post-fix 86 B
        # (fails pre-fix; proves one flat sequence at scale).
        table = self._table("longchain")
        self.assertEqual(table["op(J)J"], LONGCHAIN_LEN,
                         f"longchain op={table['op(J)J']}B want {LONGCHAIN_LEN}B")

    def test_javap_chain_merged_no_store(self) -> None:
        # javap -c audit: the chained body is one flat load/ladd
        # sequence with the root returned directly (zero terminal
        # stores since slice 18) and the merged 3l survivor (later
        # slices 12/16 fold the 1 + 2 pair; pre-fix: a store per link,
        # so this fails pre-fix on the store count).
        assert self.driver_emit is not None
        dump = _javap_op(self.driver_emit, "S10chain")
        if dump is None:
            self.skipTest("needs a JDK (javap) plus emitted classes")
        assert dump is not None
        section = None
        lines = dump.splitlines()
        for idx, line in enumerate(lines):
            if "static long op(long)" in line:
                section = "\n".join(lines[idx:])
                break
        self.assertIsNotNone(section, "op missing from javap")
        assert section is not None
        self.assertIn("long 3l", section)
        self.assertNotIn("long 1l", section)
        self.assertNotIn("long 2l", section)
        self.assertEqual(section.count("lstore"), 0)
        self.assertEqual(section.count("ladd"), 1)
        for token in ("benchmark", "nofib", "plusOne", "applySucc"):
            self.assertNotIn(token, section, token)

    def test_javap_chain3_pairwise_no_store(self) -> None:
        # The three-link chain merges pairwise with the root returned
        # directly: 1l replays, 2 + 3 merge to 5l, zero terminal stores
        # (pre-fix: a store per link, three ladds plus 2l and 3l).
        assert self.driver_emit is not None
        dump = _javap_op(self.driver_emit, "S10chain3")
        if dump is None:
            self.skipTest("needs a JDK (javap) plus emitted classes")
        assert dump is not None
        section = None
        lines = dump.splitlines()
        for idx, line in enumerate(lines):
            if "static long op(long)" in line:
                section = "\n".join(lines[idx:])
                break
        self.assertIsNotNone(section, "op missing from javap")
        assert section is not None
        self.assertIn("long 1l", section)
        self.assertIn("long 5l", section)
        self.assertNotIn("long 2l", section)
        self.assertNotIn("long 3l", section)
        self.assertEqual(section.count("lstore"), 0)
        self.assertEqual(section.count("ladd"), 2)

    def test_exact_small_values_live(self) -> None:
        # The driver checks exact small-input values internally over
        # the boundary set and refuses nonzero; reaching here means
        # they held.
        assert self.driver_proc is not None
        self.assertEqual(self.driver_proc.returncode, 0)
        self.assertIn("ok driver done", self.driver_proc.stderr)


class Slice10WorkloadOracle(Slice10DriverMixin, unittest.TestCase):
    """Positive (+): chained workers match native GHC 9.14 exactly."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _ghc_stdout(self) -> str:
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest("needs the native GHC 9.14 oracle")
        assert ghc is not None
        assert self.driver_classes is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice10-ghc-"))
        src = work / "Slice10Workload.hs"
        src.write_text(HASKELL_SRC, encoding="utf-8")
        binary = work / "w10oracle"
        proc = subprocess.run(
            [str(ghc), "-O2", "-o", str(binary), str(src)],
            capture_output=True,
            text=True,
            timeout=600,
        )
        if proc.returncode != 0:
            raise AssertionError(f"GHC oracle build failed:\n{proc.stderr}")
        proc = subprocess.run(
            [str(binary)], capture_output=True, text=True, timeout=300
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"GHC oracle failed rc={proc.returncode}\n{proc.stderr}"
            )
        return proc.stdout

    def test_workload_stdout_identical(self) -> None:
        # General Haskell programs over the emitted workers agree
        # byte-for-byte with the native 9.14 oracle, including
        # wraparound at minBound/maxBound: recursion (W1), tight loops
        # (W2), closure composition (W3), polymorphic dispatch (W4),
        # chained-worker recursion/loops/composition (W5), and case
        # dispatch plus ADT folds through both workers (W6).
        assert self.driver_proc is not None
        jvm_out = self.driver_proc.stdout
        ghc_out = self._ghc_stdout()
        self.assertEqual(jvm_out, ghc_out,
                         f"JVM worker diverges from GHC 9.14 oracle:\n"
                         f"jvm={jvm_out!r}\nghc={ghc_out!r}")

    def test_workload_lines_wellformed(self) -> None:
        # Six workload lines, each a valid signed 64-bit decimal; guards
        # against a vacuous empty-output agreement.
        assert self.driver_proc is not None
        lines = self.driver_proc.stdout.splitlines()
        self.assertEqual(len(lines), 6)
        for idx, line in enumerate(lines, start=1):
            tag, _, num = line.partition("=")
            self.assertEqual(tag, f"w{idx}")
            value = int(num)
            self.assertGreaterEqual(value, -(1 << 63))
            self.assertLess(value, 1 << 63)

    def test_fast_runtime_agrees(self) -> None:
        # The workload is property-insensitive: identical bytes under
        # fastRuntime (same headless-verifier gate as slice 7).
        assert self.driver_classes is not None
        assert self.driver_emit is not None
        compiler = _built_compiler()
        assert compiler is not None
        proc = _run_driver(self.driver_classes, self.driver_emit,
                           compiler, fast=True)
        self.assertEqual(proc.returncode, 0, f"stderr={proc.stderr}")
        assert self.driver_proc is not None
        self.assertEqual(proc.stdout, self.driver_proc.stdout)


class Slice10GatesIntact(Slice10DriverMixin, unittest.TestCase):
    """Negative (-): refusals and malformed inputs fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_refusal_probes_all_ok(self) -> None:
        # Two params, unknown opcode, forward reference, null function,
        # malformed transports, node cap, and blank name all refuse
        # through the new path (fail closed, never a partial class).
        assert self.driver_proc is not None
        for token in ("ok twoParams", "ok unknownOpcode", "ok forwardRef",
                      "ok nullFunc", "ok transport-empty",
                      "ok transport-badHead", "ok transport-exampleplus",
                      "ok nodeCap", "ok blankName", "ok refusals"):
            with self.subTest(token=token):
                self.assertIn(token, self.driver_proc.stderr, token)

    def test_truncated_class_refused(self) -> None:
        assert self.driver_emit is not None
        raw = (self.driver_emit / "S10plusOne.class").read_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"definitely not a class file........")

    def test_missing_method_measures_absent(self) -> None:
        # A missing method measures absent, never a crash or bogus zero.
        assert self.driver_emit is not None
        table = _parse_code_lengths(
            (self.driver_emit / "S10plusOne.class").read_bytes()
        )
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("op(I)I"))


class Slice10RegressionBudget(Slice10DriverMixin, unittest.TestCase):
    """Regression: the per-link spill shape is gone, pins intact."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_no_intermediate_spill_at_definition(self) -> None:
        # The pre-fix body spilled every PrimAddInt at its definition
        # with no forwarding guard; forwarded intermediates now emit
        # nothing at their site. This fails on the pre-fix source.
        body = _emit_inline_body()
        add_at = body.index("case IrV0.OP_PRIM_ADD_INT -> {")
        self.assertIn("if (forwarded[i]) {", body[add_at : add_at + 400])
        self.assertIn("continue;", body[add_at : add_at + 400])

    def test_retained_inline_check_stays_green(self) -> None:
        # The retained IrInlineCheck (allocator contract, result slot,
        # verify, x+1 samples, refusals) passes over the new emitter.
        java = _java_bin("java")
        test_dir = _built_compiler_test()
        compiler = _built_compiler()
        if java is None or test_dir is None or compiler is None:
            self.skipTest("needs built compiler-test classes plus a JDK")
        assert java is not None and test_dir is not None
        assert compiler is not None
        proc = subprocess.run(
            [str(java), "-Xverify:all",
             "-cp", str(test_dir) + os.pathsep + str(compiler),
             "ghcjvm.compiler.ir.IrInlineCheck"],
            capture_output=True,
            text=True,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 0, f"stderr={proc.stderr}")
        self.assertIn("IrInlineCheck: 9 checks passed", proc.stdout)

    def test_retained_transport_check_stays_green(self) -> None:
        # The neighboring IrTransportCheck (37 checks) is undisturbed.
        java = _java_bin("java")
        test_dir = _built_compiler_test()
        compiler = _built_compiler()
        if java is None or test_dir is None or compiler is None:
            self.skipTest("needs built compiler-test classes plus a JDK")
        assert java is not None and test_dir is not None
        assert compiler is not None
        proc = subprocess.run(
            [str(java), "-Xverify:all",
             "-cp", str(test_dir) + os.pathsep + str(compiler),
             "ghcjvm.compiler.ir.IrTransportCheck"],
            capture_output=True,
            text=True,
            timeout=300,
        )
        self.assertEqual(proc.returncode, 0, f"stderr={proc.stderr}")
        self.assertIn("IrTransportCheck: 37 checks passed", proc.stdout)


if __name__ == "__main__":
    unittest.main()


