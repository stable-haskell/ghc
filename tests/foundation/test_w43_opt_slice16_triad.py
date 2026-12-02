# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 16 (chained-add constant merging).

Diagnosis (Wave 43 general compiler optimization, INV-QUAL-006):
``javap -c`` on the slice-14 output shows every chained add
``(v + c1) + c2`` still paying a dead ``ldc``/``ladd`` pair per link:
64-bit ``long`` ``+`` is associative mod 2^64 exactly like the
reference ``ladd``, so ``(v + c1) + c2 == v + (c1 + c2)`` for every
``long`` including wraparound boundaries, yet a single-use forwarded
chain replayed ``load``/``ldc``/``ladd`` per link at its consumer and
a resident/root chain paid the full ``load``/``ldc``/``ladd``/``store``
per-link definition. The ``mergePlus`` worker (``(x + 5) + 7``) hence
emitted ``lload``/``ldc 5``/``ladd``/``ldc 7``/``ladd`` (14 code bytes
where 10 suffice), ``mergeChain`` paid three such pairs (18 B where 14
suffice -- one merge per nesting level, pairwise collapse), the
20-link ``longchain`` paid twenty (86 B where 46 suffice -- ten merged
pairs plus the single terminal store), and ``chain``/``chain3``/
``shared10`` paid theirs (14/18/17 B where 10/14/15 suffice).

Fix: a shared ``mergeOther`` helper detects the ``m + c2`` /
``c2 + m`` shape (one operand ``OP_CONST_I64``, the other a
single-use non-root forwarded ``OP_PRIM_ADD_INT`` carrying exactly
one ``OP_CONST_I64`` operand) and both sites merge it. A forwarded
chain materializes just the surviving operand plus one ``ldc`` of the
wrapped sum and a single ``ladd``; a resident or root chain definition
does the same before the terminal store. The survivor may itself be a
forwarded chain, so longer chains collapse pairwise one level per
nesting. Multi-use and root contracts are intact: a resident inner
(``mergeShared``, ``diamond``) never merges -- the inner must be
forwarded -- so shared values still spill once and the root slot still
holds the result. The retained allocator contract is unchanged
(exactly ``nodes().size()`` calls in index order), the const+const
fold keeps priority (a both-constant inner still folds to one
``ldc`` there), the identity fold keeps priority (where both apply
they agree on the same minimal bytes), non-chained adds still route
through the reference ``IntFamily`` ``+#`` emitter, and recursion
stays bounded by ``MAX_NODES`` (every survivor is a strict transitive
operand, so recursion strictly descends).
Measured ``op(J)J`` code_length (pre-fix -> post-fix): mergePlus 14 ->
10, mergeLeft 14 -> 10, mergeRight 14 -> 10, mergeChain 18 -> 14,
mergeWrap 14 -> 10, mergeNeg 14 -> 10, mergeShared 21 -> 21 (pin: no
merge through a resident spill), chain 14 -> 10, chain3 18 -> 14,
shared10 17 -> 15 (the multi-use const keeps its one spill; the
merged root no longer loads it), longchain(20) 86 -> 46; plusOne 10
-> 10, dup 10 -> 10, diamond 17 -> 17, identity 4 -> 4, foldPlus 10
-> 10, foldChain 14 -> 14, foldShared 21 -> 21, foldRoot 14 -> 14,
foldWrap 10 -> 10, foldNeg 10 -> 10, identPlus 10 -> 10, identChain
10 -> 10, identZero 10 -> 10, identShared 13 -> 13, identRoot 6 -> 6
(pins). Current re-baseline after W43 slices 18 (root returned
directly, terminal spill dropped) and 20 (zero longs to
``lconst_0``): mergePlus/mergeLeft/mergeRight/mergeWrap/mergeNeg 6,
mergeChain/chain3/foldChain 10, chain/plusOne/foldPlus/foldWrap/
foldNeg/identPlus/identChain/identZero 6, mergeShared/foldShared 17,
shared10 11, longchain 42, dup 6, diamond 13, identity/identRoot 2,
foldRoot 6, identShared 9 -- same shapes and literals, denser
encoding, byte-identical workload outputs. General use-count/opcode dispatch only: the merge sums
whatever two constants the shape carries and compares no immediate,
no benchmark, symbol, or workload constant participates in the
dispatch. Out of scope by construction (pinned boundary): the T1
transport grammar is frozen (no new node heads: sub/mul/compare stay
unrepresentable in v0, so reassociation across opcodes has no IR
form), the signed ``quotRemInt#``/narrow pairs keep their single
``ldiv``/``lrem`` instructions (slice-2 pin), the ``IrV0`` builder
refusals are untouched, the ``Codegen`` allocator needs no change,
and multi-use constants keep their one spill (rematerializing them
would cost more past four uses, so no threshold heuristic ships
here).

Supersession note: this slice improves the chain-family shapes, so
the older chain pins are superseded -- slice-8 (chain 18, shared 22),
slice-10 (chain 14, chain3 18, shared 17, longchain 86), slice-12
(chain 14), slice-14 (chain 14) -- exactly as slice-10 superseded
slice-8's chain/shared pins. Every other pin in those files is
byte-identical under this slice. Conversely, W43 slices 18 and 20
supersede this file's byte counts (same convention as above): the
merge shapes, the merge-vs-residency pins, and the differential
oracles are unchanged, only the terminal-spill and zero-load encoding
moved.

Positive (+): the merge shape exists with its pins, the bytecode
metrics below prove the dead per-link ``ldc``/``ladd`` pairs are gone
from every merged worker shape (``javap -c`` corroboration, merged
literals 12l/107l/MIN/-12l present, consumed literals 5l/7l/100l/1l
absent from merged streams, ``ladd`` counts 1/1/1/1/1/1/2 across
mergePlus/mergeLeft/mergeRight/mergeWrap/mergeNeg/mergeChain with zero
terminal stores since slice 18 returns the root directly, plus the
pairwise 10-``ladd`` longchain and the unmerged 3-``ladd``
mergeShared pin with its one inner spill kept), the GHC 9.14 differential oracle below proves the
merged workers compute exactly the native Haskell results on general
programs (recursion, tight loops, closure composition, twice/branch
dispatch across merged shapes, ADT folds, wraparound at
minBound/maxBound including the MAX+1 boundary), no
benchmark/symbol/workload-constant special-casing exists in the
touched region, and every emitted classfile verifies
(``ClassFile.verify`` empty plus ``-Xverify:all`` on every run plus
hidden-class ``Loader`` definition of every worker).

Negative (-): two-param workers, unknown opcodes, forward references,
null inputs, malformed transports, and over-cap builders still refuse
fail-closed (``IrV0.Refused``, never a partial class), truncated and
non-class bytes measure refused instead of a bogus zero, a missing
method measures absent, a resident inner never merges so shared
values stay correct, the merge helper compares no immediate, and no
new flags, system properties, or environment reads.

Regression: the pre-fix shape (chains replayed per-link
``ldc``/``ladd``, ``mergePlus`` at 14 B / ``mergeChain`` at 18 B /
``longchain`` at 86 B / ``chain`` at 14 B) is gone -- this file fails
on it (as it does on the intermediate 10/14/46 B shapes) -- while the
allocator contract, the reference-``+#`` resident path, the
const+const and identity folds, the multi-use/root residency, and the
neighboring quotRem pins stay intact; the root slot is superseded by
slice 18, which returns the worker root directly.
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

# Measured code_length bytes of `op(J)J` (pre-fix -> slice-16 post-fix
# -> current): mergePlus 14 -> 10 -> 6, mergeLeft 14 -> 10 -> 6,
# mergeRight 14 -> 10 -> 6, mergeChain 18 -> 14 -> 10, mergeWrap
# 14 -> 10 -> 6, mergeNeg 14 -> 10 -> 6, mergeShared 21 -> 21 -> 17
# (residency pin: still no merge through a resident spill), chain
# 14 -> 10 -> 6, chain3 18 -> 14 -> 10, shared10 17 -> 15 -> 11,
# longchain(20) 86 -> 46 -> 42. The later steps are W43 slice 18
# (worker root returned directly, terminal spill dropped) and slice 20
# (zero longs canonicalized to lconst_0); the GHC differential oracles
# below stayed byte-identical through both steps.
MERGEPLUS_LEN = 6
MERGELEFT_LEN = 6
MERGERIGHT_LEN = 6
MERGECHAIN_LEN = 10
MERGEWRAP_LEN = 6
MERGENEG_LEN = 6
MERGESHARED_LEN = 17
CHAIN_LEN = 6
CHAIN3_LEN = 10
SHARED10_LEN = 11
LONGCHAIN_LEN = 42
# Pins this slice must not disturb (re-baselined by slices 18/20; the
# GHC differential oracles below stayed byte-identical).
PLUSONE_LEN = 6
DUP_LEN = 6
DIAMOND_LEN = 13
IDENTITY_LEN = 2
FOLDPLUS_LEN = 6
FOLDCHAIN_LEN = 10
FOLDSHARED_LEN = 17
FOLDROOT_LEN = 6
FOLDWRAP_LEN = 6
FOLDNEG_LEN = 6
IDENTPLUS_LEN = 6
IDENTCHAIN_LEN = 6
IDENTZERO_LEN = 6
IDENTSHARED_LEN = 9
IDENTROOT_LEN = 2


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


def _merge_helper_body() -> str:
    text = _read_ir("IrBodyEmitter.java")
    start = text.index("private static int mergeOther(")
    end = text.index("private static void validate(")
    return text[start:end]


def _identity_helper_body() -> str:
    text = _read_ir("IrBodyEmitter.java")
    start = text.index("private static int identityOther(")
    end = text.index("private static int mergeOther(")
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
DRIVER_SRC = r"""// W43 slice 16 probe: emits mergePlus/mergeLeft/mergeRight/
// mergeChain/mergeWrap/mergeNeg/mergeShared plus chain/chain3/
// shared10/longchain and the slice-8/10/12/14 pins through the real
// IrBodyEmitter, verifies every class, checks exact small-input
// values internally (including MAX/MIN wraparound boundaries and the
// MAX+1 wrap edge), then runs the W1..W6 workload over the emitted
// merged workers. Stdout is exactly the six workload lines (the GHC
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

public final class W43Slice16Driver {
  private static MethodHandle PLUS;
  private static MethodHandle MERGE;
  private static MethodHandle MERGEC;
  private static MethodHandle MERGEL;

  private interface LongOp {
    long apply(long x) throws Throwable;
  }

  private enum Dir { L, C, R }

  public static void main(String[] args) throws Throwable {
    Path outdir = Path.of(args[0]);
    emit(outdir, "plusOne", IrV0.plusOne());
    emit(outdir, "chain", chain());
    emit(outdir, "chain3", chain3());
    emit(outdir, "shared10", shared10());
    emit(outdir, "dup", dup());
    emit(outdir, "diamond", diamond());
    emit(outdir, "identity", identity());
    emit(outdir, "longchain", longChain(20));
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
    emit(outdir, "mergePlus", mergePlus());
    emit(outdir, "mergeLeft", mergeLeft());
    emit(outdir, "mergeRight", mergeRight());
    emit(outdir, "mergeChain", mergeChain());
    emit(outdir, "mergeWrap", mergeWrap());
    emit(outdir, "mergeNeg", mergeNeg());
    emit(outdir, "mergeShared", mergeShared());
    PLUS = handle(IrV0.plusOne(), "Slice16LiveP");
    MERGE = handle(mergePlus(), "Slice16LiveM");
    MERGEC = handle(mergeChain(), "Slice16LiveMC");
    MERGEL = handle(mergeLeft(), "Slice16LiveML");
    exact("plus/41", step(41L), 42L);
    exact("plus/MAX", step(Long.MAX_VALUE), Long.MIN_VALUE);
    exact("mergePlus/41", merge(41L), 53L);
    exact("mergePlus/MAX", merge(Long.MAX_VALUE), Long.MIN_VALUE + 11);
    exact("mergePlus/MIN", merge(Long.MIN_VALUE), Long.MIN_VALUE + 12);
    exact("mergeLeft/41", mergeL(41L), 53L);
    exact("mergeLeft/MAX", mergeL(Long.MAX_VALUE), Long.MIN_VALUE + 11);
    exact("mergeLeft/MIN", mergeL(Long.MIN_VALUE), Long.MIN_VALUE + 12);
    exact("mergeRight/41", run(mergeRight(), 41L), 53L);
    exact("mergeRight/MAX", run(mergeRight(), Long.MAX_VALUE),
        Long.MIN_VALUE + 11);
    exact("mergeRight/MIN", run(mergeRight(), Long.MIN_VALUE),
        Long.MIN_VALUE + 12);
    exact("mergeChain/41", mergeC(41L), 153L);
    exact("mergeChain/MAX", mergeC(Long.MAX_VALUE), Long.MIN_VALUE + 111);
    exact("mergeChain/MIN", mergeC(Long.MIN_VALUE), Long.MIN_VALUE + 112);
    exact("mergeWrap/41", run(mergeWrap(), 41L), Long.MIN_VALUE + 41);
    exact("mergeWrap/0", run(mergeWrap(), 0L), Long.MIN_VALUE);
    exact("mergeWrap/MIN", run(mergeWrap(), Long.MIN_VALUE), 0L);
    exact("mergeWrap/MAX", run(mergeWrap(), Long.MAX_VALUE), -1L);
    exact("mergeNeg/41", run(mergeNeg(), 41L), 29L);
    exact("mergeNeg/0", run(mergeNeg(), 0L), -12L);
    exact("mergeNeg/MIN", run(mergeNeg(), Long.MIN_VALUE),
        Long.MAX_VALUE - 11);
    exact("mergeShared/10", run(mergeShared(), 10L), 37L);
    exact("mergeShared/MAX", run(mergeShared(), Long.MAX_VALUE), 15L);
    exact("mergeShared/MIN", run(mergeShared(), Long.MIN_VALUE), 17L);
    exact("chain/41", run(chain(), 41L), 44L);
    exact("chain3/41", run(chain3(), 41L), 47L);
    exact("shared10/10", run(shared10(), 10L), 24L);
    exact("longchain/41", run(longChain(20), 41L), 61L);
    exact("dup/21", run(dup(), 21L), 42L);
    exact("diamond/10", run(diamond(), 10L), 34L);
    exact("identity/41", run(identity(), 41L), 41L);
    exact("foldPlus/41", run(foldPlus(), 41L), 53L);
    exact("foldWrap/0", run(foldWrap(), 0L), Long.MIN_VALUE);
    exact("foldNeg/41", run(foldNeg(), 41L), 29L);
    exact("identPlus/41", run(identPlus(), 41L), 46L);
    exact("identChain/41", run(identChain(), 41L), 46L);
    exact("identZero/41", run(identZero(), 41L), 48L);
    exact("identShared/10", run(identShared(), 10L), 20L);
    exact("identRoot/41", run(identRoot(), 41L), 41L);
    long w1 = up(100000, W43Slice16Driver::merge, 41L)
        + up(7, W43Slice16Driver::merge, Long.MIN_VALUE)
        + up(3, W43Slice16Driver::merge, Long.MAX_VALUE);
    long w2 = loopSum(100000, W43Slice16Driver::merge)
        + merge(Long.MIN_VALUE) + merge(Long.MAX_VALUE);
    LongOp fp = W43Slice16Driver::merge;
    long w3 = composeN(1000, fp).apply(0L)
        + composeN(5, fp).apply(Long.MIN_VALUE)
        + composeN(3, fp).apply(Long.MAX_VALUE);
    LongOp fp2 = x -> merge(merge(x));
    long w4 = twice(fp, 41L) + twice(fp2, 41L)
        + twice(W43Slice16Driver::mergeC, 41L)
        + twice(W43Slice16Driver::mergeL, 41L)
        + twice(x -> runQuiet(mergeRight(), x), 41L)
        + twice(x -> runQuiet(mergeWrap(), x), 41L)
        + twice(x -> runQuiet(mergeNeg(), x), 41L)
        + twice(fp, Long.MAX_VALUE) + twice(fp, Long.MIN_VALUE);
    long w5 = up(50000, W43Slice16Driver::mergeC, 41L)
        + up(7, W43Slice16Driver::mergeC, Long.MIN_VALUE)
        + up(3, W43Slice16Driver::mergeC, Long.MAX_VALUE)
        + loopSum(50000, W43Slice16Driver::mergeC)
        + composeN(500, W43Slice16Driver::mergeL).apply(0L)
        + composeN(5, W43Slice16Driver::mergeL).apply(Long.MIN_VALUE)
        + composeN(3, W43Slice16Driver::mergeL).apply(Long.MAX_VALUE)
        + composeN(200, x -> runQuiet(mergeShared(), x)).apply(1L)
        + run(mergeShared(), Long.MIN_VALUE)
        + run(mergeShared(), Long.MAX_VALUE);
    long w6 = branchSum(100000) + branch(Long.MIN_VALUE)
        + branch(Long.MAX_VALUE) + twice(W43Slice16Driver::branch, 41L)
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
    int a1 = b.primAddInt(p, b.constI64(1L));
    return b.finish("chain", b.primAddInt(a1, b.constI64(2L)));
  }

  private static IrV0.IrFunc chain3() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(1L));
    int c = b.primAddInt(a, b.constI64(2L));
    return b.finish("chain3", b.primAddInt(c, b.constI64(3L)));
  }

  private static IrV0.IrFunc shared10() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int c = b.constI64(7L);
    int a1 = b.primAddInt(p, c);
    return b.finish("shared10", b.primAddInt(a1, c));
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

  private static IrV0.IrFunc mergePlus() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(5L));
    return b.finish("mergePlus", b.primAddInt(a, b.constI64(7L)));
  }

  private static IrV0.IrFunc mergeLeft() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int m = b.primAddInt(p, b.constI64(7L));
    return b.finish("mergeLeft", b.primAddInt(b.constI64(5L), m));
  }

  private static IrV0.IrFunc mergeRight() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int m = b.primAddInt(b.constI64(5L), p);
    return b.finish("mergeRight", b.primAddInt(m, b.constI64(7L)));
  }

  private static IrV0.IrFunc mergeChain() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(5L));
    int c = b.primAddInt(a, b.constI64(7L));
    return b.finish("mergeChain", b.primAddInt(c, b.constI64(100L)));
  }

  private static IrV0.IrFunc mergeWrap() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(Long.MAX_VALUE));
    return b.finish("mergeWrap", b.primAddInt(a, b.constI64(1L)));
  }

  private static IrV0.IrFunc mergeNeg() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(-5L));
    return b.finish("mergeNeg", b.primAddInt(a, b.constI64(-7L)));
  }

  private static IrV0.IrFunc mergeShared() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(5L));
    int m = b.primAddInt(a, b.constI64(7L));
    return b.finish("mergeShared", b.primAddInt(m, a));
  }

  private static void emit(Path outdir, String tag, IrV0.IrFunc f)
      throws Exception {
    ClassDesc cd = ClassDesc.of("S16" + tag);
    byte[] bytes = IrBodyEmitter.emitClass(f, cd, "op");
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      System.err.println("FAIL verify " + tag);
      System.exit(1);
    }
    Files.write(outdir.resolve("S16" + tag + ".class"), bytes);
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
        f, ClassDesc.of("S16run" + f.name()), "op");
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed for " + f.name());
    }
    MethodHandles.Lookup lookup =
        MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle h = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
    return (long) h.invokeExact(x);
  }

  private static long runQuiet(IrV0.IrFunc f, long x) {
    try {
      return run(f, x);
    } catch (Throwable t) {
      throw new AssertionError(t);
    }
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

  private static long merge(long x) throws Throwable {
    return (long) MERGE.invokeExact(x);
  }

  private static long mergeC(long x) throws Throwable {
    return (long) MERGEC.invokeExact(x);
  }

  private static long mergeL(long x) throws Throwable {
    return (long) MERGEL.invokeExact(x);
  }
  private static long branch(long x) throws Throwable {
    return ((x & 1L) == 0L) ? mergeC(x) : merge(x);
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
      ClassDesc cd = ClassDesc.of("S16refuse" + tag);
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

mergePlus :: Int -> Int
mergePlus x = x + 5 + 7

mergeLeft :: Int -> Int
mergeLeft x = 5 + (x + 7)

mergeRight :: Int -> Int
mergeRight x = (5 + x) + 7

mergeChain :: Int -> Int
mergeChain x = x + 5 + 7 + 100

mergeWrap :: Int -> Int
mergeWrap x = x + maxBound + 1

mergeNeg :: Int -> Int
mergeNeg x = x + (-5) + (-7)

mergeShared :: Int -> Int
mergeShared x = (x + 5 + 7) + (x + 5)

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

dirOf :: Int -> Dir
dirOf k = toEnum (k `mod` 3)

branch :: Int -> Int
branch i
  | even i = mergeChain i
  | otherwise = mergePlus i

branchSum :: Int -> Int
branchSum n = foldl' (+) 0 (map branch [0 .. n - 1])

dirSum :: Int -> Int
dirSum n = foldl' (+) 0 (take n (map (val . dirOf) [0 ..]))
  where
    val L = 1
    val C = 2
    val R = 3

w1, w2, w3, w4, w5, w6 :: Int
w1 = up 100000 mergePlus 41 + up 7 mergePlus minBound
  + up 3 mergePlus maxBound
w2 = loopFold 100000 mergePlus + mergePlus minBound + mergePlus maxBound
w3 = applyN 1000 mergePlus 0 + applyN 5 mergePlus minBound
  + applyN 3 mergePlus maxBound
w4 = twice mergePlus 41 + twice (mergePlus . mergePlus) 41
  + twice mergeChain 41 + twice mergeLeft 41
  + twice mergeRight 41 + twice mergeWrap 41 + twice mergeNeg 41
  + twice mergePlus maxBound + twice mergePlus minBound
w5 = up 50000 mergeChain 41 + up 7 mergeChain minBound
  + up 3 mergeChain maxBound + loopFold 50000 mergeChain
  + applyN 500 mergeLeft 0 + applyN 5 mergeLeft minBound
  + applyN 3 mergeLeft maxBound + applyN 200 mergeShared 1
  + mergeShared minBound + mergeShared maxBound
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
class Slice16StaticShape(unittest.TestCase):
    """Positive (+): the chained-add merge shape exists with its pins."""

    BANNED_NAMES = (
        "nofib", "NoFib", "benchmark", "Benchmark",
        "getName()", "foldPlus", "foldChain", "foldWrap",
        "foldNeg", "foldShared", "foldRoot", "plusOne",
        "mergePlus", "mergeLeft", "mergeRight", "mergeChain",
        "mergeWrap", "mergeNeg", "mergeShared",
        "identPlus", "identChain", "identShared", "identRoot",
        "identZero", "applySucc", "chain3", "longchain", "diamond",
        "word-bitops", "divmod", "bernoulli", "sieve",
        "fusion",
    )

    def test_merge_helper_exists(self) -> None:
        # Regression core: the pre-fix emitter had no merge arm at
        # all -- every (v + c1) + c2 replayed per-link ldc/ladd. The
        # helper plus its two call sites fail on the pre-fix source.
        helper = _merge_helper_body()
        for token in (
            "private static int mergeOther(",
            "func.nodes().get(outer).opcode() != IrV0.OP_CONST_I64",
            "!forwarded[inner]",
            "m.opcode() != IrV0.OP_PRIM_ADD_INT",
            "lhsConst == rhsConst",
            "merged[0] = ",
            "return lhsConst ? inOps[1] : inOps[0];",
            "return -1;",
        ):
            with self.subTest(token=token):
                self.assertIn(token, helper, token)

    def test_def_site_merges_to_survivor_plus_merged(self) -> None:
        # A resident or root chain becomes survivor materialization
        # plus one ldc of the wrapped sum and a single ladd before the
        # terminal store. Fails pre-fix (no mergeOther call in
        # emitInline at all).
        body = _emit_inline_body()
        for token in (
            "long[] merged = {0L};",
            "int mergedFrom = mergeOther(func, forwarded, ops, merged);",
            "if (mergedFrom >= 0) {",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, mergedFrom);",
            "ldcLong(cb, merged[0]);",
            "cb.ladd();",
            "cb.lstore(slot[i]);",
        ):
            with self.subTest(token=token):
                self.assertIn(token, body, token)

    def test_materializer_merges_to_survivor_plus_merged(self) -> None:
        # A forwarded chain materializes just the surviving operand
        # plus one merged ldc and a single ladd. Fails pre-fix (no
        # mergeOther call in emitValue at all).
        body = _emit_value_body()
        for token in (
            "long[] merged = {0L};",
            "int mergedFrom = mergeOther(func, forwarded, ops, merged);",
            "if (mergedFrom >= 0) {",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, mergedFrom);",
            "ldcLong(cb, merged[0]);",
            "cb.ladd();",
            "return;",
            "cb.ladd();",
        ):
            with self.subTest(token=token):
                self.assertIn(token, body, token)

    def test_merge_dispatch_compares_no_immediate(self) -> None:
        # INV-QUAL-006: the merge sums whatever two constants the
        # shape carries and compares no immediate at all -- not the
        # identity 0, not a benchmark, symbol, or workload constant.
        helper = _merge_helper_body()
        eqs = re.findall(r"\.imm\(\) == (-?\d+)L?", helper)
        self.assertEqual(eqs, [],
                         f"dispatch compares immediates: {eqs}")
        for token in self.BANNED_NAMES:
            with self.subTest(token=token):
                self.assertNotIn(token, helper, token)

    def test_emit_paths_have_no_fold_names(self) -> None:
        # Both emission paths stay name-free too.
        for body in (_emit_inline_body(), _emit_value_body()):
            for token in self.BANNED_NAMES:
                with self.subTest(token=token):
                    self.assertNotIn(token, body, token)

    def test_fold_priority_const_then_identity_then_merge(self) -> None:
        # The slice-12 const+const fold keeps first priority, slice-14
        # identity second, slice-16 merge third: a both-constant add
        # folds to one ldc, an identity to its survivor, and only a
        # genuine chain merges. Anything else still replays operands in
        # order with the same single ladd (slice-10 chains intact).
        body = _emit_value_body()
        fold_at = body.index("ldcLong(cb, lhs.imm() + rhs.imm());")
        ident_at = body.index("int surviving = identityOther(func, ops);")
        merge_at = body.index("int mergedFrom = mergeOther(")
        self.assertLess(fold_at, ident_at)
        self.assertLess(ident_at, merge_at)
        for token in (
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[0]);",
            "emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[1]);",
            "cb.ladd();",
            "if (!forwarded[id]) {",
            "cb.lload(slot[id]);",
        ):
            with self.subTest(token=token):
                self.assertIn(token, body, token)

    def test_def_site_priority_identity_then_merge(self) -> None:
        # Same priority at the resident/root definition site.
        body = _emit_inline_body()
        ident_at = body.index("int surviving = identityOther(func, ops);")
        merge_at = body.index("int mergedFrom = mergeOther(")
        self.assertLess(ident_at, merge_at)
        self.assertIn("cb.lstore(slot[i]);", body)

    def test_inner_must_be_forwarded(self) -> None:
        # A multi-use (resident) inner never merges: the check gates on
        # the forwarded bit, so mergeShared/diamond keep their spill.
        helper = _merge_helper_body()
        self.assertIn("!forwarded[inner]", helper)
        self.assertIn("for (int side = 0; side < 2; side++) {", helper)

    def test_root_never_forwards(self) -> None:
        # A root chain has no consumer to fold into at the use site,
        # so the def-site merge keeps the root slot live.
        body = _emit_inline_body()
        self.assertIn("i != func.root()", body)
        self.assertIn("return slot[func.root()];", body)

    def test_resident_path_keeps_reference_emitter(self) -> None:
        # Non-chained operands already resident still route through the
        # reference IntFamily `+#` emitter; only forwarded operands
        # materialize on the stack (folded, identity, or merged).
        body = _emit_inline_body()
        self.assertIn("Primops.Emitter add = new IntFamily().emitters().get", body)
        self.assertIn("add.emit(cb, new int[] {slot[ops[0]], slot[ops[1]]},",
                      body)
        self.assertIn("cb.ladd();", body)

    def test_allocator_contract_intact(self) -> None:
        # The retained allocator contract is unchanged: exactly one
        # category-2 slot per node, in index order, before any emission
        # (forwarded and merged slots simply go unused in denser code).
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
    src = work / "W43Slice16Driver.java"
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
            "W43Slice16Driver", str(emit_dir)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


MERGE_TAGS = (
    "mergePlus", "mergeLeft", "mergeRight", "mergeChain",
    "mergeWrap", "mergeNeg", "mergeShared",
)
CHAIN_TAGS = (
    "chain", "chain3", "shared10", "longchain",
)
PIN_TAGS = (
    "plusOne", "dup", "diamond", "identity",
    "foldPlus", "foldChain", "foldShared", "foldRoot",
    "foldWrap", "foldNeg",
    "identPlus", "identChain", "identShared", "identRoot", "identZero",
)


class Slice16DriverMixin:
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
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice16-"))
        cls.driver_classes, cls.driver_emit = _build_driver(work, compiler)
        assert cls.driver_classes is not None and cls.driver_emit is not None
        proc = _run_driver(cls.driver_classes, cls.driver_emit, compiler)
        if proc.returncode != 0:
            raise AssertionError(
                f"driver failed rc={proc.returncode}\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}"
            )
        for tag in MERGE_TAGS + CHAIN_TAGS + PIN_TAGS:
            path = cls.driver_emit / f"S16{tag}.class"
            if not path.is_file():
                raise AssertionError(f"driver emitted no S16{tag}.class")
        cls.driver_proc = proc


class Slice16BytecodeMetrics(Slice16DriverMixin, unittest.TestCase):
    """Positive (+): the dead per-link pairs are gone from merged workers."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _table(self, tag: str) -> dict[str, int]:
        assert self.driver_emit is not None
        return _parse_code_lengths(
            (self.driver_emit / f"S16{tag}.class").read_bytes()
        )

    def _op_section(self, tag: str) -> str:
        assert self.driver_emit is not None
        dump = _javap_op(self.driver_emit, "S16" + tag)
        if dump is None:
            self.skipTest("needs a JDK (javap) plus emitted classes")
        assert dump is not None
        lines = dump.splitlines()
        for idx, line in enumerate(lines):
            if "static long op(long)" in line:
                return "\n".join(lines[idx:])
        raise AssertionError(f"op missing from javap of S16{tag}")

    def test_mergeplus_code_length(self) -> None:
        # Single-use right-nested chain: pre-fix 14 B, post-fix 10 B,
        # current 6 B (slices 18/20: root returned directly). Fails
        # pre-fix and on the 10 B intermediate shape.
        table = self._table("mergePlus")
        self.assertEqual(table["op(J)J"], MERGEPLUS_LEN,
                         f"mergePlus op={table['op(J)J']}B want {MERGEPLUS_LEN}B")

    def test_mergeleft_code_length(self) -> None:
        # The outer const sits on the left: pre-fix 14 B, post-fix 10
        # B, current 6 B (slices 18/20). Fails pre-fix; proves the
        # c2 + m arm.
        table = self._table("mergeLeft")
        self.assertEqual(table["op(J)J"], MERGELEFT_LEN,
                         f"mergeLeft op={table['op(J)J']}B want {MERGELEFT_LEN}B")

    def test_mergeright_code_length(self) -> None:
        # The inner const sits on the left: pre-fix 14 B, post-fix 10
        # B, current 6 B (slices 18/20). Fails pre-fix; proves the
        # inner-side arm.
        table = self._table("mergeRight")
        self.assertEqual(table["op(J)J"], MERGERIGHT_LEN,
                         f"mergeRight op={table['op(J)J']}B want {MERGERIGHT_LEN}B")

    def test_mergechain_code_length(self) -> None:
        # Two stacked chains merge one level per nesting: pre-fix 18
        # B, post-fix 14 B, current 10 B (slices 18/20). Fails pre-fix;
        # proves pairwise collapse.
        table = self._table("mergeChain")
        self.assertEqual(table["op(J)J"], MERGECHAIN_LEN,
                         f"mergeChain op={table['op(J)J']}B want {MERGECHAIN_LEN}B")

    def test_mergewrap_code_length(self) -> None:
        # Wraparound merge folds MAX + 1 to MIN: pre-fix 14 B,
        # post-fix 10 B, current 6 B (slices 18/20). Fails pre-fix.
        table = self._table("mergeWrap")
        self.assertEqual(table["op(J)J"], MERGEWRAP_LEN,
                         f"mergeWrap op={table['op(J)J']}B want {MERGEWRAP_LEN}B")

    def test_mergeneg_code_length(self) -> None:
        # Negative constants merge identically: pre-fix 14 B,
        # post-fix 10 B, current 6 B (slices 18/20). Fails pre-fix.
        table = self._table("mergeNeg")
        self.assertEqual(table["op(J)J"], MERGENEG_LEN,
                         f"mergeNeg op={table['op(J)J']}B want {MERGENEG_LEN}B")

    def test_mergeshared_multiuse_stays_resident(self) -> None:
        # Pin: the multi-use inner keeps one resident spill and never
        # merges -- pre-fix 21 B, post-fix 21 B, current 17 B (slice 18
        # drops the terminal spill; the inner still spills once). Fails
        # if the merge ever fires through a resident spill.
        table = self._table("mergeShared")
        self.assertEqual(table["op(J)J"], MERGESHARED_LEN,
                         f"mergeShared op={table['op(J)J']}B want {MERGESHARED_LEN}B")

    def test_chain_code_length(self) -> None:
        # The slice-10 chain shape merges too: pre-fix 14 B, post-fix
        # 10 B, current 6 B (slices 18/20). Fails pre-fix; supersedes
        # the slice-10/12/14 pin.
        table = self._table("chain")
        self.assertEqual(table["op(J)J"], CHAIN_LEN,
                         f"chain op={table['op(J)J']}B want {CHAIN_LEN}B")

    def test_chain3_code_length(self) -> None:
        # Two-level chain merges one pair: pre-fix 18 B, post-fix 14
        # B, current 10 B (slices 18/20). Fails pre-fix; supersedes the
        # slice-10 pin.
        table = self._table("chain3")
        self.assertEqual(table["op(J)J"], CHAIN3_LEN,
                         f"chain3 op={table['op(J)J']}B want {CHAIN3_LEN}B")

    def test_shared10_code_length(self) -> None:
        # The shared const keeps its one spill while the merged root
        # no longer loads it: pre-fix 17 B, post-fix 15 B, current 11 B
        # (slices 18/20). Fails pre-fix; supersedes the slice-10 pin.
        table = self._table("shared10")
        self.assertEqual(table["op(J)J"], SHARED10_LEN,
                         f"shared10 op={table['op(J)J']}B want {SHARED10_LEN}B")

    def test_longchain_code_length(self) -> None:
        # The 20-link chain collapses pairwise: pre-fix 86 B,
        # post-fix 46 B, current 42 B (slices 18/20). Fails pre-fix;
        # supersedes the slice-10 pin.
        table = self._table("longchain")
        self.assertEqual(table["op(J)J"], LONGCHAIN_LEN,
                         f"longchain op={table['op(J)J']}B want {LONGCHAIN_LEN}B")

    def test_pins_intact(self) -> None:
        # Pins: no merge shape exists here, so earlier-slice lengths
        # track the slice-18/20 re-baseline exactly (same shapes the
        # slice-8/10/12/14 pins below assert, re-measured after the root
        # is returned directly and zero longs become lconst_0).
        want = {
            "plusOne": PLUSONE_LEN, "dup": DUP_LEN,
            "diamond": DIAMOND_LEN, "identity": IDENTITY_LEN,
            "foldPlus": FOLDPLUS_LEN, "foldChain": FOLDCHAIN_LEN,
            "foldShared": FOLDSHARED_LEN, "foldRoot": FOLDROOT_LEN,
            "foldWrap": FOLDWRAP_LEN, "foldNeg": FOLDNEG_LEN,
            "identPlus": IDENTPLUS_LEN, "identChain": IDENTCHAIN_LEN,
            "identZero": IDENTZERO_LEN, "identShared": IDENTSHARED_LEN,
            "identRoot": IDENTROOT_LEN,
        }
        for tag, length in want.items():
            with self.subTest(tag=tag):
                self.assertEqual(self._table(tag)["op(J)J"], length)

    def test_javap_mergeplus_single_ladd_merged(self) -> None:
        # load / ldc 12 / ladd with the root returned directly (no
        # terminal store since slice 18) and no consumed literal in the
        # stream (pre-fix: two ladds plus 5l and 7l, so this fails
        # pre-fix on both counts).
        section = self._op_section("mergePlus")
        self.assertIn("long 12l", section)
        self.assertNotIn("long 5l", section)
        self.assertNotIn("long 7l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_mergeleft_outer_const_side(self) -> None:
        # The c2 + m arm folds identically: one ladd, no store, the
        # 12l survivor (pre-fix: two ladds plus 5l and 7l).
        section = self._op_section("mergeLeft")
        self.assertIn("long 12l", section)
        self.assertNotIn("long 5l", section)
        self.assertNotIn("long 7l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_mergeright_inner_const_side(self) -> None:
        # The inner-left-const arm folds identically: one ladd, no
        # store, the 12l survivor (pre-fix: two ladds plus 5l/7l).
        section = self._op_section("mergeRight")
        self.assertIn("long 12l", section)
        self.assertNotIn("long 5l", section)
        self.assertNotIn("long 7l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_mergechain_pairwise(self) -> None:
        # One merge per nesting level: the 5l link replays and the
        # 7 + 100 pair merges to 107l (pre-fix: three ladds plus 7l
        # and 100l).
        section = self._op_section("mergeChain")
        self.assertIn("long 5l", section)
        self.assertIn("long 107l", section)
        self.assertNotIn("long 7l", section)
        self.assertNotIn("long 100l", section)
        self.assertEqual(section.count("ladd"), 2)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_mergewrap_min_literal(self) -> None:
        # MAX + 1 wraps to the MIN literal: one ladd, no store, no
        # MAX literal left (pre-fix: two ladds plus MAX and 1l).
        section = self._op_section("mergeWrap")
        self.assertIn("long -9223372036854775808l", section)
        self.assertNotIn("long 9223372036854775807l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_mergen_egatives(self) -> None:
        # Negative constants merge identically: one ladd, no store,
        # the -12l survivor (pre-fix: two ladds plus -5l and -7l).
        section = self._op_section("mergeNeg")
        self.assertIn("long -12l", section)
        self.assertNotIn("long -5l", section)
        self.assertNotIn("long -7l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_mergeshared_no_merge_through_spill(self) -> None:
        # Residency pin: the multi-use inner spills once and both the
        # chain link and the root replay through it -- three ladds
        # (inner definition, chain-link replay, root) with one store
        # (slice 18 drops the terminal spill; the inner spill stays),
        # and no merged literal anywhere.
        section = self._op_section("mergeShared")
        self.assertIn("long 5l", section)
        self.assertIn("long 7l", section)
        self.assertNotIn("long 12l", section)
        self.assertNotIn("long 17l", section)
        self.assertEqual(section.count("ladd"), 3)
        self.assertEqual(section.count("lstore"), 1)

    def test_javap_chain_merged(self) -> None:
        # The slice-10 chain shape merges: one ladd, no store, the
        # 3l survivor (pre-fix: two ladds plus 1l and 2l).
        section = self._op_section("chain")
        self.assertIn("long 3l", section)
        self.assertNotIn("long 1l", section)
        self.assertNotIn("long 2l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_chain3_pairwise(self) -> None:
        # One surviving link plus one merged pair: 1l replays, 2 + 3
        # merges to 5l (pre-fix: three ladds plus 2l and 3l).
        section = self._op_section("chain3")
        self.assertIn("long 1l", section)
        self.assertIn("long 5l", section)
        self.assertNotIn("long 2l", section)
        self.assertNotIn("long 3l", section)
        self.assertEqual(section.count("ladd"), 2)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_shared10_spill_kept_root_merged(self) -> None:
        # The multi-use const keeps its one spill (7l stays) while the
        # merged root loads only the 14l survivor: one ladd, one store
        # (slice 18 drops the terminal spill; the const spill stays).
        section = self._op_section("shared10")
        self.assertIn("long 14l", section)
        self.assertIn("long 7l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 1)

    def test_javap_longchain_pairwise_collapse(self) -> None:
        # Ten merged pairs, twenty consumed ones gone: only 2l in the
        # stream, ten ladds, no store (slice 18 returns the root
        # directly; pre-fix: twenty ladds plus 1l).
        section = self._op_section("longchain")
        self.assertIn("long 2l", section)
        self.assertNotIn("long 1l", section)
        self.assertEqual(section.count("ladd"), 10)
        self.assertEqual(section.count("lstore"), 0)

    def test_exact_small_values_live(self) -> None:
        # The driver checks exact small-input values internally over
        # the boundary set (wraparound merges, MAX+1, shared doubling,
        # plus the slice-8/10/12/14 pin values) and refuses nonzero;
        # reaching here means they held.
        assert self.driver_proc is not None
        self.assertEqual(self.driver_proc.returncode, 0)
        self.assertIn("ok driver done", self.driver_proc.stderr)
class Slice16WorkloadOracle(Slice16DriverMixin, unittest.TestCase):
    """Positive (+): merged workers match native GHC 9.14 exactly."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _ghc_stdout(self) -> str:
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest("needs the native GHC 9.14 oracle")
        assert ghc is not None
        assert self.driver_classes is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice16-ghc-"))
        src = work / "Slice16Workload.hs"
        src.write_text(HASKELL_SRC, encoding="utf-8")
        binary = work / "w16oracle"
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
        # General Haskell programs over the merged workers agree
        # byte-for-byte with the native 9.14 oracle, including
        # wraparound at minBound/maxBound and the MAX+1 edge:
        # recursion (W1), tight loops (W2), closure composition (W3),
        # twice/branch dispatch across merged shapes (W4), chained and
        # shared merges under recursion/loops/composition (W5), and
        # case dispatch plus ADT folds through merged workers (W6).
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
        # fastRuntime (same headless-verifier gate as slices 7/10/11/12/14).
        assert self.driver_classes is not None
        assert self.driver_emit is not None
        compiler = _built_compiler()
        assert compiler is not None
        proc = _run_driver(self.driver_classes, self.driver_emit,
                           compiler, fast=True)
        self.assertEqual(proc.returncode, 0, f"stderr={proc.stderr}")
        assert self.driver_proc is not None
        self.assertEqual(proc.stdout, self.driver_proc.stdout)


class Slice16GatesIntact(Slice16DriverMixin, unittest.TestCase):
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
        raw = (self.driver_emit / "S16mergePlus.class").read_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"definitely not a class file........")

    def test_missing_method_measures_absent(self) -> None:
        # A missing method measures absent, never a crash or bogus zero.
        assert self.driver_emit is not None
        table = _parse_code_lengths(
            (self.driver_emit / "S16mergePlus.class").read_bytes()
        )
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("op(I)I"))

    def test_merge_refuses_both_constant_inner(self) -> None:
        # A both-constant inner still folds const+const (foldPlus pins
        # 6 B after the slice-18/20 re-baseline): the merge never claims
        # it, so const-fold priority is observable in the metrics, not
        # just the source order.
        assert self.driver_emit is not None
        table = _parse_code_lengths(
            (self.driver_emit / "S16foldPlus.class").read_bytes()
        )
        self.assertEqual(table["op(J)J"], FOLDPLUS_LEN)


class Slice16RegressionBudget(Slice16DriverMixin, unittest.TestCase):
    """Regression: the dead per-link pairs are gone, pins intact."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_merge_arms_present_in_emitter(self) -> None:
        # The pre-fix emitter had no mergeOther helper and no merge
        # arm at either site: chains always replayed per-link
        # ldc/ladd. The helper plus both call sites fail on the
        # pre-fix source.
        helper = _merge_helper_body()
        self.assertIn("private static int mergeOther(", helper)
        self.assertIn("!forwarded[inner]", helper)
        inline = _emit_inline_body()
        self.assertIn("int mergedFrom = mergeOther(func, forwarded, ops, merged);",
                      inline)
        value = _emit_value_body()
        self.assertIn("int mergedFrom = mergeOther(func, forwarded, ops, merged);",
                      value)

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


