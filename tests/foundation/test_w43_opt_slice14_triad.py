# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 14 (IR single-use +0 identity folding).

Diagnosis (Wave 43 general compiler optimization, INV-QUAL-006):
``javap -c`` on the slice-12 output shows every ``x + 0`` / ``0 + x``
identity add still paying a dead ``ldc 0``/``ladd`` pair: ``0`` is the
additive identity of the 64-bit machine model, so ``x + 0 == 0 + x ==
x`` for every ``long`` including wraparound boundaries, yet a
single-use forwarded identity replayed ``load``/``ldc 0``/``ladd`` at
its consumer and a resident/root identity paid the full
``load``/``ldc``/``ladd``/``store`` definition. The ``identPlus``
worker (``(x + 0) + 5``) hence emitted ``lload``/``ldc 0``/``ladd``/
``ldc 5``/``ladd`` (14 code bytes where 10 suffice), ``identChain``
paid two such pairs inside its longer chain (18 B where 10 suffice --
both identity links collapse), the left-identity ``identZero`` paid
one (14 B where 10 suffice), the shared ``identShared`` paid one at
its multi-use definition (17 B where 13 suffice), and the root
``identRoot`` paid one with no consumer to fold into (10 B where a
plain copy at 6 B suffices) -- dead shuffles on the shared inline
path that also keep more long locals live on every worker
wrapper/thunk frame.

Fix: a shared ``identityOther`` helper detects the ``x + 0`` /
``0 + x`` shape (one operand ``OP_CONST_I64`` with immediate ``0``,
the identity element -- the only value test in the dispatch) and both
sites fold it. A forwarded identity materializes just the surviving
operand in ``emitValue`` (no ``ldc``, no ``ladd``); a resident or root
identity definition in ``emitInline`` becomes a plain copy
(materialize survivor, skipping the reference ``+#`` emitter call).
Multi-use and root contracts are intact: ``identShared`` still spills
its (now copied) value once for the two resident consumer loads, and
the root returns directly since slice 18. The retained allocator
contract is unchanged (exactly ``nodes().size()`` calls in index
order), the const+const fold keeps priority (``0 + 0`` still folds to
one ``ldc`` there), non-identity adds still route through the
reference ``IntFamily`` ``+#`` emitter, and recursion depth stays
bounded by ``MAX_NODES``.
Measured ``op(J)J`` code_length (pre-fix -> post-fix): identPlus 14 ->
10, identChain 18 -> 10, identZero 14 -> 10, identShared 17 -> 13,
identRoot 10 -> 6; plusOne 10 -> 10, chain 14 -> 14, dup 10 -> 10,
diamond 17 -> 17, identity 4 -> 4, foldPlus 10 -> 10, foldChain 14 ->
14, foldShared 21 -> 21, foldRoot 14 -> 14, foldWrap 10 -> 10,
foldNeg 10 -> 10 (pins). Re-baselined by later W43 slices (16 merged
constants, slice 18 returning the worker root directly so no terminal
spill remains, slice 20 canonicalizing zero longs to ``lconst_0``):
identPlus/identChain/identZero 6, identShared 9, identRoot 2,
plusOne/chain 6, dup 6, diamond 13, identity 2, foldPlus/foldWrap/
foldNeg/foldRoot 6, foldChain 10, foldShared 17, all with byte-identical
workload outputs. General use-count/opcode dispatch only: the
single ``0`` compared is the algebraic identity of ``+#``, not a
benchmark, symbol, or workload constant. Out of scope by construction
(pinned boundary): the T1 transport grammar is frozen (no new node
heads: sub/mul/compare stay unrepresentable in v0, so ``x - 0`` /
``x * 1`` have no IR form yet), the signed ``quotRemInt#``/narrow
pairs keep their single ``ldiv``/``lrem`` instructions (slice-2 pin),
the ``IrV0`` builder refusals are untouched, and the ``Codegen``
allocator needs no change.

Positive (+): the identity shape exists with its pins, the bytecode
metrics below prove the dead ``ldc 0``/``ladd`` pairs are gone from
every identity worker shape (``javap -c`` corroboration, no ``long
0l`` in any folded stream, zero terminal stores since slice 18
returns the root directly, ``ladd`` counts 1/1/1/1/0 across
identPlus/identChain/identZero/identShared/identRoot),
the GHC 9.14 differential oracle below proves the folded workers
compute exactly the native Haskell results on general programs
(recursion, tight loops, closure composition, case dispatch through
identity and plain workers, ADT folds, wraparound boundaries),
no benchmark/symbol/workload-constant special-casing exists in the
touched region, and every emitted classfile verifies
(``ClassFile.verify`` empty plus ``-Xverify:all`` on every run).

Negative (-): two-param workers, unknown opcodes, forward references,
null inputs, malformed transports, and over-cap builders still refuse
fail-closed (``IrV0.Refused``, never a partial class); truncated and
non-class bytes measure refused instead of a bogus zero; a missing
method measures absent; multi-use and root identities still spill so
shared values stay correct; no new flags, system properties, or
environment reads.

Regression: the pre-fix shape (identity adds replayed with
``ldc 0``/``ladd``, ``identPlus`` at 14 B / ``identChain`` at 18 B /
``identZero`` at 14 B / ``identShared`` at 17 B / ``identRoot`` at 10
B) is gone -- this file fails on it (as it does on the intermediate
10 / 10 / 10 / 13 / 6 B shapes) -- while the allocator contract, the
reference-``+#`` resident path, the const+const fold, the multi-use
residency, and the neighboring quotRem pins stay intact; the root
slot is superseded by slice 18, which returns the worker root
directly with zero terminal spill.
"""

from __future__ import annotations

import os
import re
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
# current): identPlus 14 -> 10 -> 6, identChain 18 -> 10 -> 6,
# identZero 14 -> 10 -> 6, identShared 17 -> 13 -> 9, identRoot
# 10 -> 6 -> 2. The later steps are W43 slice 16 (merged constants),
# slice 18 (worker root returned directly, terminal spill dropped) and
# slice 20 (zero longs canonicalized to lconst_0); the GHC
# differential oracles below stayed byte-identical through every step.
IDENTPLUS_LEN = 6
IDENTCHAIN_LEN = 6
IDENTZERO_LEN = 6
IDENTSHARED_LEN = 9
IDENTROOT_LEN = 2
# Slice-8/10/12 pins this slice must not disturb (re-baselined by
# slices 16/18/20; the GHC differential oracles below stayed
# byte-identical).
PLUSONE_LEN = 6
CHAIN_LEN = 6
DUP_LEN = 6
DIAMOND_LEN = 13
IDENTITY_LEN = 2
FOLDPLUS_LEN = 6
FOLDCHAIN_LEN = 10
FOLDSHARED_LEN = 17
FOLDROOT_LEN = 6
FOLDWRAP_LEN = 6
FOLDNEG_LEN = 6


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
    end = text.index("private static int identityOther(")
    return text[start:end]


def _identity_helper_body() -> str:
    text = _read_ir("IrBodyEmitter.java")
    start = text.index("private static int identityOther(")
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
DRIVER_SRC = r"""// W43 slice 14 probe: emits identPlus/identChain/identShared/identRoot/
// identZero plus plusOne/chain/dup/diamond/identity and the slice-12
// fold workers through the real IrBodyEmitter, verifies every class,
// checks exact small-input values internally (including MAX/MIN
// identity boundaries), then runs the W1..W6 workload over the emitted
// identity workers. Stdout is exactly the six workload lines (the GHC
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

public final class W43Slice14Driver {
  private static MethodHandle PLUS;
  private static MethodHandle IDENT;
  private static MethodHandle IDENTC;
  private static MethodHandle IDENTZ;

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
    emit(outdir, "identPlus", identPlus());
    emit(outdir, "identChain", identChain());
    emit(outdir, "identShared", identShared());
    emit(outdir, "identRoot", identRoot());
    emit(outdir, "identZero", identZero());
    PLUS = handle(IrV0.plusOne(), "Slice14LiveP");
    IDENT = handle(identPlus(), "Slice14LiveI");
    IDENTC = handle(identChain(), "Slice14LiveIC");
    IDENTZ = handle(identZero(), "Slice14LiveIZ");
    exact("plus/41", step(41L), 42L);
    exact("plus/MAX", step(Long.MAX_VALUE), Long.MIN_VALUE);
    exact("identPlus/41", ident(41L), 46L);
    exact("identPlus/MAX", ident(Long.MAX_VALUE), Long.MIN_VALUE + 4);
    exact("identPlus/MIN", ident(Long.MIN_VALUE), Long.MIN_VALUE + 5);
    exact("identChain/41", identC(41L), 46L);
    exact("identChain/MAX", identC(Long.MAX_VALUE), Long.MIN_VALUE + 4);
    exact("identChain/MIN", identC(Long.MIN_VALUE), Long.MIN_VALUE + 5);
    exact("identZero/41", identZ(41L), 48L);
    exact("identZero/MAX", identZ(Long.MAX_VALUE), Long.MIN_VALUE + 6);
    exact("identZero/MIN", identZ(Long.MIN_VALUE), Long.MIN_VALUE + 7);
    exact("identShared/10", run(identShared(), 10L), 20L);
    exact("identShared/MAX", run(identShared(), Long.MAX_VALUE), -2L);
    exact("identShared/MIN", run(identShared(), Long.MIN_VALUE), 0L);
    exact("identRoot/41", run(identRoot(), 41L), 41L);
    exact("identRoot/MAX", run(identRoot(), Long.MAX_VALUE),
        Long.MAX_VALUE);
    exact("identRoot/MIN", run(identRoot(), Long.MIN_VALUE),
        Long.MIN_VALUE);
    exact("chain/41", run(chain(), 41L), 44L);
    exact("dup/21", run(dup(), 21L), 42L);
    exact("diamond/10", run(diamond(), 10L), 34L);
    exact("identity/41", run(identity(), 41L), 41L);
    exact("foldPlus/41", run(foldPlus(), 41L), 53L);
    exact("foldWrap/0", run(foldWrap(), 0L), Long.MIN_VALUE);
    exact("foldNeg/41", run(foldNeg(), 41L), 29L);
    long w1 = up(100000, W43Slice14Driver::ident, 41L)
        + up(7, W43Slice14Driver::ident, Long.MIN_VALUE)
        + up(3, W43Slice14Driver::ident, Long.MAX_VALUE);
    long w2 = loopSum(100000, W43Slice14Driver::ident)
        + ident(Long.MIN_VALUE) + ident(Long.MAX_VALUE);
    LongOp fp = W43Slice14Driver::ident;
    long w3 = composeN(1000, fp).apply(0L)
        + composeN(5, fp).apply(Long.MIN_VALUE)
        + composeN(3, fp).apply(Long.MAX_VALUE);
    LongOp fp2 = x -> ident(ident(x));
    long w4 = twice(fp, 41L) + twice(fp2, 41L)
        + twice(W43Slice14Driver::identC, 41L)
        + twice(W43Slice14Driver::identZ, 41L)
        + twice(fp, Long.MAX_VALUE) + twice(fp, Long.MIN_VALUE);
    long w5 = up(50000, W43Slice14Driver::identC, 41L)
        + up(7, W43Slice14Driver::identC, Long.MIN_VALUE)
        + up(3, W43Slice14Driver::identC, Long.MAX_VALUE)
        + loopSum(50000, W43Slice14Driver::identC)
        + composeN(500, W43Slice14Driver::identZ).apply(0L)
        + composeN(5, W43Slice14Driver::identZ).apply(Long.MIN_VALUE)
        + composeN(3, W43Slice14Driver::identZ).apply(Long.MAX_VALUE);
    long w6 = branchSum(100000) + branch(Long.MIN_VALUE)
        + branch(Long.MAX_VALUE) + twice(W43Slice14Driver::branch, 41L)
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

  private static IrV0.IrFunc identPlus() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a1 = b.primAddInt(p, b.constI64(0L));
    return b.finish("identPlus", b.primAddInt(a1, b.constI64(5L)));
  }

  private static IrV0.IrFunc identChain() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a1 = b.primAddInt(p, b.constI64(0L));
    int a2 = b.primAddInt(a1, b.constI64(0L));
    return b.finish("identChain", b.primAddInt(a2, b.constI64(5L)));
  }

  private static IrV0.IrFunc identShared() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(0L));
    return b.finish("identShared", b.primAddInt(a, a));
  }

  private static IrV0.IrFunc identRoot() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    return b.finish("identRoot", b.primAddInt(p, b.constI64(0L)));
  }

  private static IrV0.IrFunc identZero() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a1 = b.primAddInt(b.constI64(0L), p);
    return b.finish("identZero", b.primAddInt(a1, b.constI64(7L)));
  }

  private static void emit(Path outdir, String tag, IrV0.IrFunc f)
      throws Exception {
    ClassDesc cd = ClassDesc.of("S14" + tag);
    byte[] bytes = IrBodyEmitter.emitClass(f, cd, "op");
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      System.err.println("FAIL verify " + tag);
      System.exit(1);
    }
    Files.write(outdir.resolve("S14" + tag + ".class"), bytes);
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
        f, ClassDesc.of("S14run" + f.name()), "op");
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

  private static long ident(long x) throws Throwable {
    return (long) IDENT.invokeExact(x);
  }

  private static long identC(long x) throws Throwable {
    return (long) IDENTC.invokeExact(x);
  }

  private static long identZ(long x) throws Throwable {
    return (long) IDENTZ.invokeExact(x);
  }
  private static long branch(long x) throws Throwable {
    return ((x & 1L) == 0L) ? identC(x) : ident(x);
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
      ClassDesc cd = ClassDesc.of("S14refuse" + tag);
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

identPlus :: Int -> Int
identPlus x = x + 0 + 5

identChain :: Int -> Int
identChain x = x + 0 + 0 + 5

identZero :: Int -> Int
identZero x = 0 + x + 7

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
  | even i = identChain i
  | otherwise = identPlus i

branchSum :: Int -> Int
branchSum n = foldl' (+) 0 (map branch [0 .. n - 1])

dirSum :: Int -> Int
dirSum n = foldl' (+) 0 (take n (map dirVal (cycle [L, C, R])))

w1, w2, w3, w4, w5, w6 :: Int
w1 = up 100000 identPlus 41 + up 7 identPlus minBound
  + up 3 identPlus maxBound
w2 = loopFold 100000 identPlus + identPlus minBound + identPlus maxBound
w3 = applyN 1000 identPlus 0 + applyN 5 identPlus minBound
  + applyN 3 identPlus maxBound
w4 = twice identPlus 41 + twice (identPlus . identPlus) 41
  + twice identChain 41 + twice identZero 41
  + twice identPlus maxBound + twice identPlus minBound
w5 = up 50000 identChain 41 + up 7 identChain minBound
  + up 3 identChain maxBound + loopFold 50000 identChain
  + applyN 500 identZero 0 + applyN 5 identZero minBound
  + applyN 3 identZero maxBound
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
class Slice14StaticShape(unittest.TestCase):
    """Positive (+): the +0 identity folding shape exists with its pins."""

    BANNED_NAMES = (
        "nofib", "NoFib", "benchmark", "Benchmark",
        "getName()", "foldPlus", "foldChain", "foldWrap",
        "foldNeg", "foldShared", "foldRoot", "plusOne",
        "identPlus", "identChain", "identShared", "identRoot",
        "identZero", "applySucc", "chain3", "longchain", "diamond",
        "word-bitops", "divmod", "bernoulli", "sieve",
        "fusion",
    )

    def test_identity_helper_exists(self) -> None:
        # Regression core: the pre-fix emitter had no identity arm at
        # all -- every x + 0 replayed load/ldc0/ladd. The helper plus
        # its two call sites fail on the pre-fix source.
        helper = _identity_helper_body()
        for token in (
            "private static int identityOther(",
            "lhs.opcode() == IrV0.OP_CONST_I64",
            "rhs.opcode() == IrV0.OP_CONST_I64",
            "lhs.imm() == 0L",
            "rhs.imm() == 0L",
            "return ops[1];",
            "return ops[0];",
            "return -1;",
        ):
            with self.subTest(token=token):
                self.assertIn(token, helper, token)

    def test_def_site_folds_identity_to_copy(self) -> None:
        # A resident or root identity becomes a plain copy: materialize
        # the survivor plus the terminal store, skipping the reference
        # emitter call. Fails pre-fix (no identityOther call in
        # emitInline at all).
        body = _emit_inline_body()
        for token in (
            "int surviving = identityOther(func, ops);",
            "if (surviving >= 0) {",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, surviving);",
            "cb.lstore(slot[i]);",
        ):
            with self.subTest(token=token):
                self.assertIn(token, body, token)

    def test_materializer_folds_identity(self) -> None:
        # A forwarded identity materializes just the surviving operand
        # with no ladd. Fails pre-fix (no identityOther call in
        # emitValue at all).
        body = _emit_value_body()
        for token in (
            "int surviving = identityOther(func, ops);",
            "if (surviving >= 0) {",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, surviving);",
            "return;",
            "cb.ladd();",
        ):
            with self.subTest(token=token):
                self.assertIn(token, body, token)

    def test_identity_dispatch_is_opcode_plus_identity_only(self) -> None:
        # INV-QUAL-006: the only value compared is the additive identity
        # 0 (x + 0 == x for every long). No other immediate, benchmark,
        # symbol, or workload constant participates in the dispatch.
        helper = _identity_helper_body()
        eqs = re.findall(r"\.imm\(\) == (-?\d+)L?", helper)
        self.assertEqual(eqs, ["0", "0"],
                         f"dispatch compares non-identity constants: {eqs}")
        for token in self.BANNED_NAMES:
            with self.subTest(token=token):
                self.assertNotIn(token, helper, token)

    def test_emit_paths_have_no_fold_names(self) -> None:
        # Both emission paths stay name-free too.
        for body in (_emit_inline_body(), _emit_value_body()):
            for token in self.BANNED_NAMES:
                with self.subTest(token=token):
                    self.assertNotIn(token, body, token)

    def test_const_fold_still_first_in_materializer(self) -> None:
        # The slice-12 const+const fold keeps priority: 0 + 0 folds to
        # one ldc there, and anything else still replays operands in
        # order with the same single ladd (slice-10 chains intact).
        body = _emit_value_body()
        fold_at = body.index("ldcLong(cb, lhs.imm() + rhs.imm());")
        ident_at = body.index("int surviving = identityOther(func, ops);")
        self.assertLess(fold_at, ident_at)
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
        # A root identity has no consumer to fold into at the use site,
        # so the def-site copy keeps the root slot live (identRoot pins
        # this live at 6 B).
        body = _emit_inline_body()
        self.assertIn("i != func.root()", body)
        self.assertIn("return slot[func.root()];", body)

    def test_resident_path_keeps_reference_emitter(self) -> None:
        # Non-identity operands already resident still route through the
        # reference IntFamily `+#` emitter; only forwarded operands
        # materialize on the stack (folded when constant, surviving
        # operand when identity).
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
    src = work / "W43Slice14Driver.java"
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
            "W43Slice14Driver", str(emit_dir)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


IDENT_TAGS = (
    "identPlus", "identChain", "identShared", "identRoot", "identZero",
)
PIN_TAGS = (
    "plusOne", "chain", "dup", "diamond", "identity",
    "foldPlus", "foldChain", "foldShared", "foldRoot",
    "foldWrap", "foldNeg",
)


class Slice14DriverMixin:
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
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice14-"))
        cls.driver_classes, cls.driver_emit = _build_driver(work, compiler)
        assert cls.driver_classes is not None and cls.driver_emit is not None
        proc = _run_driver(cls.driver_classes, cls.driver_emit, compiler)
        if proc.returncode != 0:
            raise AssertionError(
                f"driver failed rc={proc.returncode}\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}"
            )
        for tag in IDENT_TAGS + PIN_TAGS:
            path = cls.driver_emit / f"S14{tag}.class"
            if not path.is_file():
                raise AssertionError(f"driver emitted no S14{tag}.class")
        cls.driver_proc = proc


class Slice14BytecodeMetrics(Slice14DriverMixin, unittest.TestCase):
    """Positive (+): the dead identity pairs are gone from folded workers."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _table(self, tag: str) -> dict[str, int]:
        assert self.driver_emit is not None
        return _parse_code_lengths(
            (self.driver_emit / f"S14{tag}.class").read_bytes()
        )

    def _op_section(self, tag: str) -> str:
        assert self.driver_emit is not None
        dump = _javap_op(self.driver_emit, "S14" + tag)
        if dump is None:
            self.skipTest("needs a JDK (javap) plus emitted classes")
        assert dump is not None
        lines = dump.splitlines()
        for idx, line in enumerate(lines):
            if "static long op(long)" in line:
                return "\n".join(lines[idx:])
        raise AssertionError(f"op missing from javap of S14{tag}")

    def test_identplus_code_length(self) -> None:
        # Single-use right identity inside a consumer: pre-fix 14 B,
        # post-fix 10 B, current 6 B (slices 18/20; fails pre-fix and
        # on the 10 B shape).
        table = self._table("identPlus")
        self.assertEqual(table["op(J)J"], IDENTPLUS_LEN,
                         f"identPlus op={table['op(J)J']}B want {IDENTPLUS_LEN}B")

    def test_identchain_code_length(self) -> None:
        # Two stacked identities collapse together: pre-fix 18 B,
        # post-fix 10 B, current 6 B (slices 18/20; fails pre-fix and
        # on the 10 B shape; proves the fold composes through
        # forwarded intermediates recursively).
        table = self._table("identChain")
        self.assertEqual(table["op(J)J"], IDENTCHAIN_LEN,
                         f"identChain op={table['op(J)J']}B want {IDENTCHAIN_LEN}B")

    def test_identzero_code_length(self) -> None:
        # Left identity folds identically: pre-fix 14 B, post-fix
        # 10 B, current 6 B (slices 18/20; fails pre-fix and on the
        # 10 B shape; proves the 0 + x arm).
        table = self._table("identZero")
        self.assertEqual(table["op(J)J"], IDENTZERO_LEN,
                         f"identZero op={table['op(J)J']}B want {IDENTZERO_LEN}B")

    def test_identshared_multiuse_stays_resident(self) -> None:
        # Pin with a fold: the multi-use identity keeps one resident
        # spill, but the definition is now a plain copy (no ladd):
        # pre-fix 17 B, post-fix 13 B, current 9 B (slice 18 drops
        # the terminal spill; the copy spill stays; fails pre-fix and
        # on the 13 B shape).
        table = self._table("identShared")
        self.assertEqual(table["op(J)J"], IDENTSHARED_LEN,
                         f"identShared op={table['op(J)J']}B want {IDENTSHARED_LEN}B")

    def test_identroot_stays_resident_copy(self) -> None:
        # Pin with a fold: a root identity has no consumer to fold
        # into, so the definition becomes a plain copy: pre-fix 10 B,
        # post-fix 6 B, current 2 B (slice 18 returns the root
        # directly; fails pre-fix and on the 6 B shape).
        table = self._table("identRoot")
        self.assertEqual(table["op(J)J"], IDENTROOT_LEN,
                         f"identRoot op={table['op(J)J']}B want {IDENTROOT_LEN}B")

    def test_slice8_10_12_pins_intact(self) -> None:
        # Pins: no identity shape exists here, so earlier-slice lengths
        # track the same slice-16/18/20 re-baseline (oracles
        # byte-identical).
        want = {
            "plusOne": PLUSONE_LEN, "chain": CHAIN_LEN,
            "dup": DUP_LEN, "diamond": DIAMOND_LEN,
            "identity": IDENTITY_LEN, "foldPlus": FOLDPLUS_LEN,
            "foldChain": FOLDCHAIN_LEN, "foldShared": FOLDSHARED_LEN,
            "foldRoot": FOLDROOT_LEN, "foldWrap": FOLDWRAP_LEN,
            "foldNeg": FOLDNEG_LEN,
        }
        for tag, length in want.items():
            with self.subTest(tag=tag):
                self.assertEqual(self._table(tag)["op(J)J"], length)

    def test_javap_identplus_single_ladd_no_zero(self) -> None:
        # javap -c audit: load / ldc 5 / ladd with the root returned
        # directly (no terminal store since slice 18) and no long 0l
        # in the stream (pre-fix: two ladds plus a 0l, so this fails
        # pre-fix on both counts).
        section = self._op_section("identPlus")
        self.assertIn("long 5l", section)
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_identchain_both_links_gone(self) -> None:
        # Both stacked identities collapse: one ladd, no store, one
        # surviving constant, no 0l (pre-fix: three ladds, two 0l).
        section = self._op_section("identChain")
        self.assertIn("long 5l", section)
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_identzero_left_arm(self) -> None:
        # The 0 + x arm folds identically: one ladd, no store, the 7l
        # survivor, no 0l (pre-fix: two ladds plus a 0l).
        section = self._op_section("identZero")
        self.assertIn("long 7l", section)
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_identshared_copy_plus_consumer_add(self) -> None:
        # Residency pin with a fold: the multi-use definition is a
        # plain copy (no ladd there) and the resident root routes
        # through the reference emitter (one ladd total, one store
        # since slice 18 drops the terminal spill -- the copy spill
        # stays -- no 0l anywhere; pre-fix: two ladds plus a 0l).
        section = self._op_section("identShared")
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("lstore"), 1)
        self.assertEqual(section.count("ladd"), 1)

    def test_javap_identroot_copy_no_ladd(self) -> None:
        # Residency pin with a fold: the root identity is a plain
        # load with the root returned directly (zero ladds, zero
        # stores, no 0l; pre-fix: one ladd plus a 0l and a store).
        section = self._op_section("identRoot")
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("lstore"), 0)
        self.assertEqual(section.count("ladd"), 0)

    def test_exact_small_values_live(self) -> None:
        # The driver checks exact small-input values internally over
        # the boundary set (MAX/MIN identities, shared doubling,
        # root copy, plus the slice-8/10/12 pin values) and refuses
        # nonzero; reaching here means they held.
        assert self.driver_proc is not None
        self.assertEqual(self.driver_proc.returncode, 0)
        self.assertIn("ok driver done", self.driver_proc.stderr)
class Slice14WorkloadOracle(Slice14DriverMixin, unittest.TestCase):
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
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice14-ghc-"))
        src = work / "Slice14Workload.hs"
        src.write_text(HASKELL_SRC, encoding="utf-8")
        binary = work / "w14oracle"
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
        # identity shapes (W4), chained-worker recursion/loops/
        # composition with wraparound (W5), and case dispatch plus ADT
        # folds through identity workers (W6).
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
        # fastRuntime (same headless-verifier gate as slices 7/10/11/12).
        assert self.driver_classes is not None
        assert self.driver_emit is not None
        compiler = _built_compiler()
        assert compiler is not None
        proc = _run_driver(self.driver_classes, self.driver_emit,
                           compiler, fast=True)
        self.assertEqual(proc.returncode, 0, f"stderr={proc.stderr}")
        assert self.driver_proc is not None
        self.assertEqual(proc.stdout, self.driver_proc.stdout)


class Slice14GatesIntact(Slice14DriverMixin, unittest.TestCase):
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
        raw = (self.driver_emit / "S14identPlus.class").read_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"definitely not a class file........")

    def test_missing_method_measures_absent(self) -> None:
        # A missing method measures absent, never a crash or bogus zero.
        assert self.driver_emit is not None
        table = _parse_code_lengths(
            (self.driver_emit / "S14identPlus.class").read_bytes()
        )
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("op(I)I"))


class Slice14RegressionBudget(Slice14DriverMixin, unittest.TestCase):
    """Regression: the dead identity pair is gone, pins intact."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_identity_arms_present_in_emitter(self) -> None:
        # The pre-fix emitter had no identityOther helper and no
        # identity arm at either site: identity adds always replayed
        # with ldc 0 / ladd. The helper plus both call sites fail on
        # the pre-fix source.
        helper = _identity_helper_body()
        self.assertIn("lhs.imm() == 0L", helper)
        self.assertIn("rhs.imm() == 0L", helper)
        inline = _emit_inline_body()
        self.assertIn("int surviving = identityOther(func, ops);", inline)
        value = _emit_value_body()
        self.assertIn("int surviving = identityOther(func, ops);", value)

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

