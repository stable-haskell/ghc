# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 12 (IR single-use const+const add folding).

Diagnosis (Wave 43 general compiler optimization, INV-QUAL-006):
``javap -c`` on the slice-10 output shows every single-use ``PrimAddInt``
over two ``ConstI64`` operands still paying a dead ``ldc``/``ldc``/
``ladd`` triple at its consumer: ``IrBodyEmitter.emitValue`` replayed
the two constant leaves and re-added them on the stack even though the
add of two constants is itself a constant. The ``foldPlus`` worker
(``x + (5 + 7)``) hence emitted ``lload``/``ldc 5``/``ldc 7``/``ladd``/
``ladd`` (14 code bytes where 10 suffice), ``foldChain`` paid the same
triple inside its longer chain (18 B where 14 suffice), and the wrapped
(``foldWrap``) and negative (``foldNeg``) shapes paid it too (14 B where
10 suffice) -- dead shuffles on the shared inline path that also keep
more long locals live on every worker wrapper/thunk frame.

Fix: the forwarded-intermediate materializer folds a single-use
non-root ``PrimAddInt`` whose two operand nodes are both ``OP_CONST_I64``
into one ``ldc`` of the wrapped Java ``long`` sum. The fold dispatches
on operand opcodes only, never on specific constant values, and Java
``long`` ``+`` wraps mod 2^64 exactly like the reference ``ladd`` (and
GHC ``Int`` ``+#`` on the 64-bit model), so the folded constant is
identical, including ``MAX + 1 == MIN`` wraparound and negative sums.
Multi-use const-adds keep the resident spill (``foldShared`` still
verifies at its pinned 17 B: one shared ``ldc``/``ldc``/``ladd``/store
plus the reference ``+#`` consumer) while the root returns directly
(``foldRoot`` at 6 B since slice 18), so shared values still load
from one slot. The retained allocator contract is unchanged
(exactly ``nodes().size()`` calls in index order), the
resident-resident add still routes through the reference ``IntFamily``
``+#`` emitter, and recursion depth stays bounded by ``MAX_NODES``.
Measured ``op(J)J`` code_length (pre-fix -> post-fix): foldPlus 14 ->
10, foldChain 18 -> 14, foldWrap 14 -> 10, foldNeg 14 -> 10,
foldShared 21 -> 21 (pin), foldRoot 14 -> 14 (pin); plusOne 10 -> 10,
chain 14 -> 14, dup 10 -> 10, diamond 17 -> 17, identity 4 -> 4 (pins).
Re-baselined by later W43 slices (16 merged constants, slice 18
returning the worker root directly so no terminal spill remains,
slice 20 canonicalizing zero longs to ``lconst_0``): foldPlus/
foldWrap/foldNeg/foldRoot 6, foldChain 10, foldShared 17, plusOne/
chain 6, dup 6, diamond 13, identity 2, all with byte-identical
workload outputs. General use-count/opcode dispatch only: no
benchmark, symbol, or constant-value names in the touched region.
Out of scope by
construction (pinned boundary): the T1 transport grammar is frozen
(no new node heads: sub/mul/compare stay unrepresentable in v0), the
signed ``quotRemInt#``/narrow pairs keep their single ``ldiv``/``lrem``
instructions (slice-2 pin), the ``IrV0`` builder refusals are
untouched, and the ``Codegen`` allocator needs no change.

Positive (+): the folding shape exists with its pins, the bytecode
metrics below prove the dead triples are gone from every folded worker
shape (``javap -c`` corroboration, zero terminal stores since slice
18 returns the root directly, ``long 12l`` folded constant in the
stream), the GHC 9.14 differential oracle below
proves the folded workers compute exactly the native Haskell results
on general programs (recursion, tight loops, closure composition,
case dispatch through folded and plain workers, ADT folds,
wraparound boundaries including ``MAX + 1``), no
benchmark/symbol/constant-value special-casing exists in the touched
region, and every emitted classfile verifies (``ClassFile.verify``
empty plus ``-Xverify:all`` on every run).

Negative (-): two-param workers, unknown opcodes, forward references,
null inputs, malformed transports, and over-cap builders still refuse
fail-closed (``IrV0.Refused``, never a partial class); truncated and
non-class bytes measure refused instead of a bogus zero; a missing
method measures absent; multi-use and root const-adds still spill so
shared values stay correct; no new flags, system properties, or
environment reads.

Regression: the pre-fix shape (single-use const+const adds replayed
as ``ldc``/``ldc``/``ladd`` at the consumer, ``foldPlus`` at 14 B /
``foldChain`` at 18 B / ``foldWrap``/``foldNeg`` at 14 B) is gone --
this file fails on it (as it does on the intermediate 10 / 14 B
shapes) -- while the allocator contract, the reference-``+#``
resident path, the multi-use residency, and the neighboring quotRem
pins stay intact; the root slot is superseded by slice 18, which
returns the worker root directly with zero terminal spill.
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
# current): foldPlus 14 -> 10 -> 6, foldChain 18 -> 14 -> 10, foldWrap
# 14 -> 10 -> 6, foldNeg 14 -> 10 -> 6, foldShared 21 -> 21 -> 17
# (residency pin: still no fold through a resident spill), foldRoot
# 14 -> 14 -> 6. The later steps are W43 slice 16 (merged constants),
# slice 18 (worker root returned directly, terminal spill dropped) and
# slice 20 (zero longs canonicalized to lconst_0); the GHC
# differential oracles below stayed byte-identical through every step.
FOLDPLUS_LEN = 6
FOLDCHAIN_LEN = 10
FOLDSHARED_LEN = 17
FOLDROOT_LEN = 6
FOLDWRAP_LEN = 6
FOLDNEG_LEN = 6
# Slice-8/10 pins this slice must not disturb (re-baselined by slices
# 16/18/20; the GHC differential oracles below stayed byte-identical).
PLUSONE_LEN = 6
CHAIN_LEN = 6
DUP_LEN = 6
DIAMOND_LEN = 13
IDENTITY_LEN = 2


def _read_ir(name: str) -> str:
    return (IR_SRC / name).read_text(encoding="utf-8")


def _emit_inline_body() -> str:
    text = _read_ir("IrBodyEmitter.java")
    start = text.index("public static int emitInline(")
    end = text.index("private static void emitValue(")
    return text[start:end]


def _emit_value_body() -> str:
    text = _read_ir("IrBodyEmitter.java")
    start = text.index("private static void emitValue(")
    end = text.index("private static void validate(")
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


DRIVER_SRC = r"""// W43 slice 12 probe: emits foldPlus/foldChain/foldShared/foldRoot/
// foldWrap/foldNeg plus plusOne/chain/dup/diamond/identity pins through
// the real IrBodyEmitter, verifies every class, checks exact
// small-input values internally (including MAX+1 wraparound and
// negative sums), then runs the W1..W6 workload over the emitted
// fold workers. Stdout is exactly the six workload lines (the GHC
// differential compares them byte-for-byte); refusal probes log to
// stderr. Any failure exits nonzero (fail closed, never a guessed
// value).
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

public final class W43Slice12Driver {
  private static MethodHandle PLUS;
  private static MethodHandle FOLDPLUS;
  private static MethodHandle FOLDCHAIN;
  private static MethodHandle FOLDWRAP;
  private static MethodHandle FOLDNEG;

  private interface LongOp {
    long apply(long x) throws Throwable;
  }

  private enum Dir { L, C, R }

  public static void main(String[] args) throws Throwable {
    Path outdir = Path.of(args[0]);
    emit(outdir, "plusOne", IrV0.plusOne());
    emit(outdir, "chain", chain());
    emit(outdir, "dup", dup());
    emit(outdir, "diamond", diamond());
    emit(outdir, "identity", identity());
    emit(outdir, "foldPlus", foldPlus());
    emit(outdir, "foldChain", foldChain());
    emit(outdir, "foldShared", foldShared());
    emit(outdir, "foldRoot", foldRoot());
    emit(outdir, "foldWrap", foldWrap());
    emit(outdir, "foldNeg", foldNeg());
    PLUS = handle(IrV0.plusOne(), "Slice12LiveP");
    FOLDPLUS = handle(foldPlus(), "Slice12LiveFP");
    FOLDCHAIN = handle(foldChain(), "Slice12LiveFC");
    FOLDWRAP = handle(foldWrap(), "Slice12LiveFW");
    FOLDNEG = handle(foldNeg(), "Slice12LiveFN");
    exact("plus/41", step(41L), 42L);
    exact("plus/MAX", step(Long.MAX_VALUE), Long.MIN_VALUE);
    exact("foldPlus/41", foldPlus(41L), 53L);
    exact("foldPlus/MAX", foldPlus(Long.MAX_VALUE), Long.MIN_VALUE + 11);
    exact("foldPlus/MIN", foldPlus(Long.MIN_VALUE), Long.MIN_VALUE + 12);
    exact("foldChain/41", foldChain(41L), 153L);
    exact("foldChain/MAX", foldChain(Long.MAX_VALUE), Long.MIN_VALUE + 111);
    exact("foldChain/MIN", foldChain(Long.MIN_VALUE), Long.MIN_VALUE + 112);
    exact("foldShared/10", run(foldShared(), 10L), 24L);
    exact("foldShared/MAX", run(foldShared(), Long.MAX_VALUE), 24L);
    exact("foldShared/MIN", run(foldShared(), Long.MIN_VALUE), 24L);
    exact("foldRoot/41", run(foldRoot(), 41L), 12L);
    exact("foldRoot/MIN", run(foldRoot(), Long.MIN_VALUE), 12L);
    exact("foldWrap/0", foldWrap(0L), Long.MIN_VALUE);
    exact("foldWrap/1", foldWrap(1L), Long.MIN_VALUE + 1);
    exact("foldWrap/MAX", foldWrap(Long.MAX_VALUE), -1L);
    exact("foldWrap/MIN", foldWrap(Long.MIN_VALUE), 0L);
    exact("foldWrap/41", foldWrap(41L), Long.MIN_VALUE + 41);
    exact("foldNeg/41", foldNeg(41L), 29L);
    exact("foldNeg/MAX", foldNeg(Long.MAX_VALUE), Long.MAX_VALUE - 12);
    exact("foldNeg/MIN", foldNeg(Long.MIN_VALUE), Long.MAX_VALUE - 11);
    exact("chain/41", run(chain(), 41L), 44L);
    exact("dup/21", run(dup(), 21L), 42L);
    exact("diamond/10", run(diamond(), 10L), 34L);
    exact("identity/41", run(identity(), 41L), 41L);
    long w1 = up(100000, W43Slice12Driver::foldPlus, 41L)
        + up(7, W43Slice12Driver::foldPlus, Long.MIN_VALUE)
        + up(3, W43Slice12Driver::foldPlus, Long.MAX_VALUE);
    long w2 = loopSum(100000, W43Slice12Driver::foldPlus)
        + foldPlus(Long.MIN_VALUE) + foldPlus(Long.MAX_VALUE);
    LongOp fp = W43Slice12Driver::foldPlus;
    long w3 = composeN(1000, fp).apply(0L)
        + composeN(5, fp).apply(Long.MIN_VALUE)
        + composeN(3, fp).apply(Long.MAX_VALUE);
    LongOp fp2 = x -> foldPlus(foldPlus(x));
    long w4 = twice(fp, 41L) + twice(fp2, 41L)
        + twice(W43Slice12Driver::foldChain, 41L)
        + twice(W43Slice12Driver::foldNeg, 41L)
        + twice(fp, Long.MAX_VALUE) + twice(fp, Long.MIN_VALUE);
    long w5 = up(50000, W43Slice12Driver::foldChain, 41L)
        + up(7, W43Slice12Driver::foldChain, Long.MIN_VALUE)
        + up(3, W43Slice12Driver::foldChain, Long.MAX_VALUE)
        + loopSum(50000, W43Slice12Driver::foldChain)
        + composeN(500, W43Slice12Driver::foldWrap).apply(0L)
        + composeN(5, W43Slice12Driver::foldWrap).apply(Long.MIN_VALUE)
        + composeN(3, W43Slice12Driver::foldWrap).apply(Long.MAX_VALUE);
    long w6 = branchSum(100000) + branch(Long.MIN_VALUE)
        + branch(Long.MAX_VALUE) + twice(W43Slice12Driver::branch, 41L)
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

  private static IrV0.IrFunc foldPlus() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int inner = b.primAddInt(b.constI64(5L), b.constI64(7L));
    return b.finish("foldPlus", b.primAddInt(p, inner));
  }

  private static IrV0.IrFunc foldChain() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a1 = b.primAddInt(b.constI64(5L), b.constI64(7L));
    int a2 = b.primAddInt(a1, b.constI64(100L));
    return b.finish("foldChain", b.primAddInt(p, a2));
  }

  private static IrV0.IrFunc foldShared() {
    IrV0.Builder b = new IrV0.Builder();
    b.param(0);
    int a = b.primAddInt(b.constI64(5L), b.constI64(7L));
    return b.finish("foldShared", b.primAddInt(a, a));
  }

  private static IrV0.IrFunc foldRoot() {
    IrV0.Builder b = new IrV0.Builder();
    b.param(0);
    return b.finish("foldRoot",
        b.primAddInt(b.constI64(5L), b.constI64(7L)));
  }

  private static IrV0.IrFunc foldWrap() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int inner = b.primAddInt(b.constI64(Long.MAX_VALUE), b.constI64(1L));
    return b.finish("foldWrap", b.primAddInt(p, inner));
  }

  private static IrV0.IrFunc foldNeg() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int inner = b.primAddInt(b.constI64(-5L), b.constI64(-7L));
    return b.finish("foldNeg", b.primAddInt(p, inner));
  }

  private static void emit(Path outdir, String tag, IrV0.IrFunc f)
      throws Exception {
    ClassDesc cd = ClassDesc.of("S12" + tag);
    byte[] bytes = IrBodyEmitter.emitClass(f, cd, "op");
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      System.err.println("FAIL verify " + tag);
      System.exit(1);
    }
    Files.write(outdir.resolve("S12" + tag + ".class"), bytes);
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
        f, ClassDesc.of("S12run" + f.name()), "op");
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
    return (long) PLUS.invokeExact(x);
  }

  private static long foldPlus(long x) throws Throwable {
    return (long) FOLDPLUS.invokeExact(x);
  }

  private static long foldChain(long x) throws Throwable {
    return (long) FOLDCHAIN.invokeExact(x);
  }

  private static long foldWrap(long x) throws Throwable {
    return (long) FOLDWRAP.invokeExact(x);
  }

  private static long foldNeg(long x) throws Throwable {
    return (long) FOLDNEG.invokeExact(x);
  }

  private static long branch(long x) throws Throwable {
    return ((x & 1L) == 0L) ? foldChain(x) : foldPlus(x);
  }

  private static long up(int n, LongOp f, long x) throws Throwable {
    if (n <= 0) {
      return x;
    }
    return up(n - 1, f, f.apply(x));
  }

  private static long loopSum(int n, LongOp f) throws Throwable {
    long acc = 0L;
    for (long i = 0; i < n; i++) {
      acc += f.apply(i);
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
      ClassDesc cd = ClassDesc.of("S12refuse" + tag);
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

foldPlus :: Int -> Int
foldPlus x = x + 12

foldChain :: Int -> Int
foldChain x = x + 112

foldNeg :: Int -> Int
foldNeg x = x + (-12)

foldWrap :: Int -> Int
foldWrap x = x + (maxBound + 1)

up :: Int -> (Int -> Int) -> Int -> Int
up n f x
  | n <= 0 = x
  | otherwise = up (n - 1) f (f x)

loopFold :: Int -> (Int -> Int) -> Int
loopFold n f = foldl' (\acc i -> acc + f i) 0 [0 .. n - 1]

applyN :: Int -> (Int -> Int) -> Int -> Int
applyN n f = foldr (.) id (replicate n f)

twice :: (Int -> Int) -> Int -> Int
twice f x = f (f x)

data Dir = L | C | R deriving (Enum, Bounded)

dirVal :: Dir -> Int
dirVal L = 1
dirVal C = 2
dirVal R = 3

branch :: Int -> Int
branch i
  | even i = foldChain i
  | otherwise = foldPlus i

branchSum :: Int -> Int
branchSum n = foldl' (+) 0 (map branch [0 .. n - 1])

dirSum :: Int -> Int
dirSum n = foldl' (+) 0 (take n (map dirVal (cycle [L, C, R])))

w1, w2, w3, w4, w5, w6 :: Int
w1 = up 100000 foldPlus 41 + up 7 foldPlus minBound + up 3 foldPlus maxBound
w2 = loopFold 100000 foldPlus + foldPlus minBound + foldPlus maxBound
w3 = applyN 1000 foldPlus 0 + applyN 5 foldPlus minBound
  + applyN 3 foldPlus maxBound
w4 = twice foldPlus 41 + twice (foldPlus . foldPlus) 41
  + twice foldChain 41 + twice foldNeg 41
  + twice foldPlus maxBound + twice foldPlus minBound
w5 = up 50000 foldChain 41 + up 7 foldChain minBound
  + up 3 foldChain maxBound + loopFold 50000 foldChain
  + applyN 500 foldWrap 0 + applyN 5 foldWrap minBound
  + applyN 3 foldWrap maxBound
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


class Slice12StaticShape(unittest.TestCase):
    """Positive (+): the const+const folding shape exists with its pins."""

    def test_folding_decision_exists(self) -> None:
        # Regression core: the pre-fix materializer replayed every
        # forwarded intermediate as operands-plus-ladd, even when both
        # operands are constants. This fails pre-fix (no fold in
        # emitValue at all).
        body = _emit_value_body()
        for token in (
            "IrV0.Node lhs = func.nodes().get(ops[0]);",
            "IrV0.Node rhs = func.nodes().get(ops[1]);",
            "lhs.opcode() == IrV0.OP_CONST_I64",
            "rhs.opcode() == IrV0.OP_CONST_I64",
            "ldcLong(cb, lhs.imm() + rhs.imm());",
        ):
            with self.subTest(token=token):
                self.assertIn(token, body, token)

    def test_fold_dispatches_on_opcode_not_value(self) -> None:
        # INV-QUAL-006: the fold dispatches on operand opcodes and sums
        # the actual immediates -- no literal constant, benchmark,
        # symbol, or posture name participates. The exact computed-sum
        # token proves no hardcoded result.
        body = _emit_value_body()
        self.assertIn("ldcLong(cb, lhs.imm() + rhs.imm());", body)
        for token in ("nofib", "NoFib", "benchmark", "Benchmark",
                      "getName()", "foldPlus", "foldChain", "foldWrap",
                      "foldNeg", "foldShared", "foldRoot", "plusOne",
                      "applySucc", "chain3", "longchain", "diamond",
                      "word-bitops", "divmod", "bernoulli", "sieve",
                      "fusion"):
            with self.subTest(token=token):
                self.assertNotIn(token, body, token)

    def test_emit_inline_has_no_fold_names(self) -> None:
        # The inline path itself stays name-free too.
        body = _emit_inline_body()
        for token in ("nofib", "NoFib", "benchmark", "Benchmark",
                      "getName()", "foldPlus", "foldChain", "foldWrap",
                      "foldNeg", "foldShared", "foldRoot", "plusOne",
                      "applySucc"):
            with self.subTest(token=token):
                self.assertNotIn(token, body, token)

    def test_non_const_intermediates_still_replay(self) -> None:
        # The fold is one arm: anything else still replays operands in
        # order with the same single ladd (slice-10 chains intact).
        body = _emit_value_body()
        for token in (
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[0]);",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[1]);",
            "cb.ladd();",
            "if (!forwarded[id]) {",
            "cb.lload(slot[id]);",
        ):
            with self.subTest(token=token):
                self.assertIn(token, body, token)

    def test_root_never_forwards(self) -> None:
        # A root const-add stays resident: the caller loads the result
        # slot after emitInline returns, so there is no consumer to
        # fold into (foldRoot pins this live at 14 B).
        body = _emit_inline_body()
        self.assertIn("i != func.root()", body)
        self.assertIn("return slot[func.root()];", body)

    def test_resident_path_keeps_reference_emitter(self) -> None:
        # Operands already resident still route through the reference
        # IntFamily `+#` emitter; only forwarded operands materialize
        # on the stack (folded when both are constants).
        body = _emit_inline_body()
        self.assertIn("Primops.Emitter add = new IntFamily().emitters().get", body)
        self.assertIn("add.emit(cb, new int[] {slot[ops[0]], slot[ops[1]]},",
                      body)
        self.assertIn("cb.ladd();", body)

    def test_allocator_contract_intact(self) -> None:
        # The retained allocator contract is unchanged: exactly one
        # category-2 slot per node, in index order, before any emission
        # (forwarded and folded slots simply go unused in denser code).
        body = _emit_inline_body()
        self.assertIn("slot[i] = allocateWordLocal.getAsInt();", body)
        alloc_at = body.index("slot[i] = allocateWordLocal.getAsInt();")
        uses_at = body.index("int[] uses = new int[size];")
        self.assertLess(alloc_at, uses_at)
        self.assertIn("validate(func);", body)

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
    src = work / "W43Slice12Driver.java"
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
            "W43Slice12Driver", str(emit_dir)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class Slice12DriverMixin:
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
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice12-"))
        cls.driver_classes, cls.driver_emit = _build_driver(work, compiler)
        assert cls.driver_classes is not None and cls.driver_emit is not None
        proc = _run_driver(cls.driver_classes, cls.driver_emit, compiler)
        if proc.returncode != 0:
            raise AssertionError(
                f"driver failed rc={proc.returncode}\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}"
            )
        for tag in ("plusOne", "chain", "dup", "diamond", "identity",
                    "foldPlus", "foldChain", "foldShared", "foldRoot",
                    "foldWrap", "foldNeg"):
            path = cls.driver_emit / f"S12{tag}.class"
            if not path.is_file():
                raise AssertionError(f"driver emitted no S12{tag}.class")
        cls.driver_proc = proc


class Slice12BytecodeMetrics(Slice12DriverMixin, unittest.TestCase):
    """Positive (+): the dead const triples are gone from folded workers."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _table(self, tag: str) -> dict[str, int]:
        assert self.driver_emit is not None
        return _parse_code_lengths(
            (self.driver_emit / f"S12{tag}.class").read_bytes()
        )

    def _op_section(self, tag: str) -> str:
        assert self.driver_emit is not None
        dump = _javap_op(self.driver_emit, "S12" + tag)
        if dump is None:
            self.skipTest("needs a JDK (javap) plus emitted classes")
        assert dump is not None
        lines = dump.splitlines()
        for idx, line in enumerate(lines):
            if "static long op(long)" in line:
                return "\n".join(lines[idx:])
        raise AssertionError(f"op missing from javap of S12{tag}")

    def test_foldplus_code_length(self) -> None:
        # Single-use const+const inner: pre-fix 14 B, post-fix 10 B,
        # current 6 B (slices 16/18/20; fails pre-fix and on the
        # 10 B intermediate shape).
        table = self._table("foldPlus")
        self.assertEqual(table["op(J)J"], FOLDPLUS_LEN,
                         f"foldPlus op={table['op(J)J']}B want {FOLDPLUS_LEN}B")

    def test_foldchain_code_length(self) -> None:
        # Folded inner inside a longer chain: pre-fix 18 B, post-fix
        # 14 B, current 10 B (slices 16/18; fails pre-fix and on the
        # 14 B shape; proves the fold composes with chaining).
        table = self._table("foldChain")
        self.assertEqual(table["op(J)J"], FOLDCHAIN_LEN,
                         f"foldChain op={table['op(J)J']}B want {FOLDCHAIN_LEN}B")

    def test_foldwrap_foldneg_code_lengths(self) -> None:
        # Wraparound and negative constant pairs fold identically:
        # pre-fix 14 B each, post-fix 10 B, current 6 B each (slices
        # 18/20; both fail pre-fix and on the 10 B shape).
        for tag, want in (("foldWrap", FOLDWRAP_LEN),
                          ("foldNeg", FOLDNEG_LEN)):
            with self.subTest(tag=tag):
                table = self._table(tag)
                self.assertEqual(table["op(J)J"], want,
                                 f"{tag} op={table['op(J)J']}B want {want}B")

    def test_foldshared_multiuse_stays_resident(self) -> None:
        # Pin: the multi-use const-add keeps its spill (def-site
        # ldc/ldc/ladd/store) and the root routes through the reference
        # emitter: 21 B pre- and post-fix, 17 B current (slice 18 drops
        # the terminal spill; the def-site spill stays).
        table = self._table("foldShared")
        self.assertEqual(table["op(J)J"], FOLDSHARED_LEN)

    def test_foldroot_stays_resident(self) -> None:
        # Pin: a root const-add has no consumer to fold into, so the
        # folded constant still materializes at its site: pre-fix
        # 14 B, post-fix 14 B, current 6 B (slice 18 returns the root
        # directly; the unused argument homing spill stays).
        table = self._table("foldRoot")
        self.assertEqual(table["op(J)J"], FOLDROOT_LEN)

    def test_slice8_10_pins_intact(self) -> None:
        # Pins: no folded shape exists here, so slice-8/10 lengths track
        # the same slice-16/18/20 re-baseline (oracles byte-identical).
        for tag, want in (("plusOne", PLUSONE_LEN), ("chain", CHAIN_LEN),
                          ("dup", DUP_LEN), ("diamond", DIAMOND_LEN),
                          ("identity", IDENTITY_LEN)):
            with self.subTest(tag=tag):
                self.assertEqual(self._table(tag)["op(J)J"], want)

    def test_javap_foldplus_single_folded_ldc(self) -> None:
        # javap -c audit: the folded body is load / ldc 12 / ladd with
        # the root returned directly (no terminal store since slice 18;
        # pre-fix: two ladds and no 12l, so this fails pre-fix on the
        # ladd count).
        section = self._op_section("foldPlus")
        self.assertIn("long 12l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_foldchain_fold_inside_chain(self) -> None:
        # The three-link materialization folds the const pair and replays
        # the rest: exactly two ladds, no store, both folded (12) and
        # replayed (100) constants present (pre-fix: three ladds).
        section = self._op_section("foldChain")
        self.assertIn("long 12l", section)
        self.assertIn("long 100l", section)
        self.assertEqual(section.count("ladd"), 2)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_foldwrap_folds_wraparound(self) -> None:
        # MAX + 1 folds to one MIN constant with no terminal store
        # (pre-fix: two ladds plus a store).
        section = self._op_section("foldWrap")
        self.assertIn("long -9223372036854775808l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_foldneg_folds_negative(self) -> None:
        # -5 + -7 folds to one -12 constant with no terminal store
        # (pre-fix: two ladds plus a store).
        section = self._op_section("foldNeg")
        self.assertIn("long -12l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_foldshared_keeps_two_ladds(self) -> None:
        # Residency pin: the shared const-add still replays 5/7/ladd at
        # its definition and the multi-use root still replays through
        # the reference emitter (two stores since slice 18 drops the
        # terminal spill -- the argument homing and the def-site spill
        # stay -- two ladds).
        section = self._op_section("foldShared")
        self.assertIn("long 5l", section)
        self.assertIn("long 7l", section)
        self.assertEqual(section.count("lstore"), 2)
        self.assertEqual(section.count("ladd"), 2)

    def test_javap_foldroot_keeps_resident_add(self) -> None:
        # Residency pin: the root const-add still materializes its
        # folded 12l at its site with no consumer to fold into (one
        # store for the unused argument homing, zero ladds since the
        # 5 + 7 pair folds; pre-fix: two ladds and no 12l).
        section = self._op_section("foldRoot")
        self.assertIn("long 12l", section)
        self.assertEqual(section.count("lstore"), 1)
        self.assertEqual(section.count("ladd"), 0)

    def test_exact_small_values_live(self) -> None:
        # The driver checks exact small-input values internally over
        # the boundary set (including MAX+1 wraparound and negative
        # sums) and refuses nonzero; reaching here means they held.
        assert self.driver_proc is not None
        self.assertEqual(self.driver_proc.returncode, 0)
        self.assertIn("ok driver done", self.driver_proc.stderr)


class Slice12WorkloadOracle(Slice12DriverMixin, unittest.TestCase):
    """Positive (+): folded workers match native GHC 9.14 exactly."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _ghc_stdout(self) -> str:
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest("needs the native GHC 9.14 oracle")
        assert ghc is not None
        assert self.driver_classes is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice12-ghc-"))
        src = work / "Slice12Workload.hs"
        src.write_text(HASKELL_SRC, encoding="utf-8")
        binary = work / "w12oracle"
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
        # General Haskell programs over the folded workers agree
        # byte-for-byte with the native 9.14 oracle, including
        # wraparound at minBound/maxBound: recursion (W1), tight loops
        # (W2), closure composition (W3), twice/branch dispatch across
        # fold shapes (W4), chained-worker recursion/loops/composition
        # with wraparound (W5), and case dispatch plus ADT folds
        # through both folded workers (W6).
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
        # fastRuntime (same headless-verifier gate as slices 7/10/11).
        assert self.driver_classes is not None
        assert self.driver_emit is not None
        compiler = _built_compiler()
        assert compiler is not None
        proc = _run_driver(self.driver_classes, self.driver_emit,
                           compiler, fast=True)
        self.assertEqual(proc.returncode, 0, f"stderr={proc.stderr}")
        assert self.driver_proc is not None
        self.assertEqual(proc.stdout, self.driver_proc.stdout)


class Slice12GatesIntact(Slice12DriverMixin, unittest.TestCase):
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
        raw = (self.driver_emit / "S12foldPlus.class").read_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"definitely not a class file........")

    def test_missing_method_measures_absent(self) -> None:
        # A missing method measures absent, never a crash or bogus zero.
        assert self.driver_emit is not None
        table = _parse_code_lengths(
            (self.driver_emit / "S12foldPlus.class").read_bytes()
        )
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("op(I)I"))


class Slice12RegressionBudget(Slice12DriverMixin, unittest.TestCase):
    """Regression: the dead const triple is gone, pins intact."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_fold_arm_present_in_emit_value(self) -> None:
        # The pre-fix materializer had no const+const arm: a forwarded
        # const+const add always replayed operands-plus-ladd. The fold
        # guard plus its early return fail on the pre-fix source.
        body = _emit_value_body()
        add_at = body.index("case IrV0.OP_PRIM_ADD_INT -> {")
        arm = body[add_at : add_at + 900]
        self.assertIn("OP_CONST_I64", arm)
        self.assertIn("ldcLong(cb, lhs.imm() + rhs.imm());", arm)
        self.assertIn("return;", arm)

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
        # The neighboring IrTransportCheck (37 checks) is undisturbed:
        # the frozen T1 grammar gains no node heads.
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




