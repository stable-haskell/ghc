# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 20 (canonical zero long loads).

Diagnosis (Wave 43 general compiler optimization, INV-QUAL-006):
``javap -c`` on the slice-18-post output shows every worker carrying a
literal ``0L`` paying a three-byte ``ldc2_w`` plus a constant-pool
``Long`` entry where the single-byte ``lconst_0`` (no pool entry)
suffices: ``CodeBuilder.ldc(long)`` always emits ``ldc2_w``, even for
the all-zero long (verified by disassembly probing: ``ldc(0L)`` ->
``ldc2_w``, ``ldc(1L)`` -> ``ldc2_w``, while an explicit ``lconst_0``
is one byte). The zero arises in general workers -- a bare ``0L``
root, a both-constant ``0 + 0`` fold, or a chained merge computing to
zero (``(x + 5) + -5``, ``(x + MIN) + MIN`` which wraps to ``0``) --
so each surviving zero load is dead density on every emission path
(standalone body, inline def site, and forwarded materialization).

Fix: every long-constant load in ``IrBodyEmitter`` routes through one
canonical loader ``ldcLong(cb, v)``: ``0L`` emits ``lconst_0`` and
every other value emits the reference ``ldc2_w``. The dispatch
compares only the immediate against the all-zero long -- no
benchmark, symbol, or workload constant participates -- and the
pushed value is identical for every program, including wraparound
folds that compute to zero. ``1L`` deliberately keeps its
``ldc2_w``: canonicalizing it would move the slice-18 ``plusOne`` /
``chain3`` regression pins, so it stays a later re-baselining slice;
this file pins ``const1``/``plusZeroOne``/``plusOne``/``chain3``
unchanged as the standing guard of that deferred scope. Measured
``op(J)J`` code_length (pre-fix -> post-fix): const0 6 -> 4,
foldZero 6 -> 4, mergeToZero 6 -> 4, mergeMinMin 6 -> 4,
chainZero 6 -> 4, sharedZero 7 -> 5; const1 6, plusZeroOne 6,
zeroRoot 2, and all eight neighbor pins byte-identical.

Scope note: the slice brief names ``MstgToJvmClass.java`` (a
``codegen/`` worker emitter). No such file exists in this worktree
(verified by filename search): the actual worker bytecode writer is
``ir/IrBodyEmitter.java`` over the reference ``IntFamily`` ``+#``
emitter, and this slice optimizes exactly its long-constant
emission -- compact canonical loads under the same C2 density
rationale, outside the already-pinned ``+#`` add-chain folds.
Pinned out of scope (neighbors byte-identical): the T1 transport
grammar, the signed ``quotRemInt#``/narrow single-``ldiv``/``lrem``
pairs, the ``IrV0`` builder refusals, the inline allocator contract
(one slot per node, result slot), and multi-use residency.

Positive (+): the canonical-loader shape exists with its pins, the
bytecode metrics below prove every zero load is now ``lconst_0``
(``javap -c`` corroboration: zero streams carry ``lconst_0`` and no
``long 0l`` literal; ``1L`` streams still carry ``ldc2_w`` with no
``lconst``), the live driver below proves the zero workers compute
exactly the pre-fix values on general programs (boundary set plus
MAX/MIN wraparound edges, seeded-style loops, closure composition,
twice/branch dispatch, ADT folds), the GHC 9.14 differential oracle
below proves byte-identical workload outputs over zero-heavy general
Haskell programs, no benchmark/symbol/workload-constant special-casing
exists in the touched region, and every emitted classfile verifies
(``ClassFile`` parse plus ``-Xverify:all`` on every run plus
hidden-class ``Loader`` definition of every worker).

Negative (-): two-param workers, unknown opcodes, forward references,
null bodies/functions, malformed transports, and over-cap builders
still refuse fail-closed on both the body and inline paths
(``IrV0.Refused``, never a partial class), truncated and non-class
bytes measure refused instead of a bogus zero, a missing method
measures absent, a resident zero spill is kept (never eliminated),
and no new flags, system properties, or environment reads exist in
the touched region.

Regression: the pre-fix shape (bare ``cb.ldc(long)`` at the worker
load sites -- const0 at 6 B, mergeMinMin at 6 B, sharedZero at 7 B)
is gone -- this file fails on it -- while the non-root spill layout,
the ``emitInline`` result slot, the reference-``+#`` resident path,
every fold priority, the multi-use residency, the ``1L`` lane, and
the neighboring quotRem pins stay intact.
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

# Measured code_length bytes of `op(J)J` (pre-fix -> post-fix):
# const0 6 -> 4, foldZero 6 -> 4, mergeToZero 6 -> 4,
# mergeMinMin 6 -> 4, chainZero 6 -> 4, sharedZero 7 -> 5.
# Unchanged by construction (1L lane + neighbors): const1 6,
# plusZeroOne 6, zeroRoot 2, plusOne 6, chain 6, chain3 14,
# mergePlus 6, identity 2, foldRoot 6, mergeShared 17,
# longchain(20) 42.
CONST0_LEN = 4
CONST1_LEN = 6
FOLDZERO_LEN = 4
MERGETOZERO_LEN = 4
MERGEMINMIN_LEN = 4
PLUSZEROONE_LEN = 6
ZEROOT_LEN = 2
CHAINZERO_LEN = 4
SHAREDZERO_LEN = 5
# Neighbor pins (slice-18 budget, byte-identical post-fix).
PLUSONE_LEN = 6
CHAIN_LEN = 6
CHAIN3_LEN = 10
MERGEPLUS_LEN = 6
IDENTITY_LEN = 2
FOLDROOT_LEN = 6
MERGESHARED_LEN = 17
LONGCHAIN_LEN = 42


def _read_ir(name: str) -> str:
    return (IR_SRC / name).read_text(encoding="utf-8")


def _emitter_src() -> str:
    return _read_ir("IrBodyEmitter.java")


def _emit_body_src() -> str:
    text = _emitter_src()
    start = text.index("public static void emitBody(")
    end = text.index("\n  /**", start)
    return text[start:end]


def _emit_inline_body() -> str:
    text = _emitter_src()
    start = text.index("public static int emitInline(")
    end = text.index("private static void emitValue(")
    return text[start:end]


def _emit_value_body() -> str:
    text = _emitter_src()
    start = text.index("private static void emitValue(")
    end = text.index("private static int identityOther(")
    return text[start:end]


def _loader_body() -> str:
    text = _emitter_src()
    start = text.index("private static void ldcLong(")
    end = text.index("private static void validate(")
    # The loader sits directly before validate; the window covers the
    # helper plus its doc comment back to the merge helper's end.
    head = text.rindex("/**", 0, start)
    return text[head:end]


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


def _build_driver(work: Path, compiler: Path) -> tuple[Path, Path]:
    """Compile the embedded driver; return (classes_dir, emit_dir)."""
    javac = _java_bin("javac")
    if javac is None:
        raise unittest.SkipTest("needs a JDK (javac)")
    src = work / "W43Slice20Driver.java"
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
            "W43Slice20Driver", str(emit_dir)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


ZERO_TAGS = (
    "const0", "const1", "foldZero", "mergeToZero", "mergeMinMin",
    "plusZeroOne", "zeroRoot", "chainZero", "sharedZero",
)
NEIGHBOR_TAGS = (
    "plusOne", "chain", "chain3", "mergePlus",
    "identity", "foldRoot", "mergeShared", "longchain",
)
DRIVER_SRC = r"""// W43 slice 20 probe: emits the nine zero-lane workers plus eight
// slice-18 neighbor pins through the real IrBodyEmitter, verifies
// every class, checks exact values internally (boundary set plus
// MAX/MIN wraparound edges, where (x + MIN) + MIN wraps back to x),
// then runs the W1..W6 workload over the zero workers. Stdout is
// exactly the six workload lines (the GHC differential compares them
// byte-for-byte); refusal probes log to stderr. Any failure exits
// nonzero (fail closed, never a guessed value).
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

public final class W43Slice20Driver {
  private static MethodHandle AZO;
  private static MethodHandle MZ;
  private static MethodHandle MM;
  private static MethodHandle CZ;
  private static MethodHandle SZ;
  private static MethodHandle ZI;

  private interface LongOp {
    long apply(long x) throws Throwable;
  }

  private enum Dir { L, C, R }

  public static void main(String[] args) throws Throwable {
    Path outdir = Path.of(args[0]);
    emit(outdir, "const0", constZero());
    emit(outdir, "const1", constOne());
    emit(outdir, "foldZero", foldZero());
    emit(outdir, "mergeToZero", mergeToZero());
    emit(outdir, "mergeMinMin", mergeMinMin());
    emit(outdir, "plusZeroOne", plusZeroOne());
    emit(outdir, "zeroRoot", zeroRoot());
    emit(outdir, "chainZero", chainZero());
    emit(outdir, "sharedZero", sharedZero());
    emit(outdir, "plusOne", IrV0.plusOne());
    emit(outdir, "chain", chain());
    emit(outdir, "chain3", chain3());
    emit(outdir, "mergePlus", mergePlus());
    emit(outdir, "identity", identity());
    emit(outdir, "foldRoot", foldRoot());
    emit(outdir, "mergeShared", mergeShared());
    emit(outdir, "longchain", longChain(20));
    AZO = handle(plusZeroOne(), "Slice20LiveAZO");
    MZ = handle(mergeToZero(), "Slice20LiveMZ");
    MM = handle(mergeMinMin(), "Slice20LiveMM");
    CZ = handle(chainZero(), "Slice20LiveCZ");
    SZ = handle(sharedZero(), "Slice20LiveSZ");
    ZI = handle(zeroRoot(), "Slice20LiveZI");
    long[] edges = {41L, 0L, 1L, -1L, 5L, -5L,
        Long.MAX_VALUE, Long.MIN_VALUE,
        Long.MAX_VALUE - 1, Long.MIN_VALUE + 1};
    for (long x : edges) {
      exact("const0/" + x, run(constZero(), x), 0L);
      exact("const1/" + x, run(constOne(), x), 1L);
      exact("foldZero/" + x, run(foldZero(), x), 0L);
      exact("mergeToZero/" + x, run(mergeToZero(), x), x + 5 + (-5));
      exact("mergeMinMin/" + x, run(mergeMinMin(), x), x);
      exact("plusZeroOne/" + x, run(plusZeroOne(), x), x + 0 + 1);
      exact("zeroRoot/" + x, run(zeroRoot(), x), 0 + x + 0);
      exact("chainZero/" + x, run(chainZero(), x), x + 1 + (-1));
      exact("sharedZero/" + x, run(sharedZero(), x), x + 0 + 0);
    }
    exact("mergeMinMin/MAX+MIN+MIN", run(mergeMinMin(), Long.MAX_VALUE),
        Long.MAX_VALUE);
    exact("chainZeroWrap/MAX", run(chainZero(), Long.MAX_VALUE),
        Long.MAX_VALUE);
    exact("chainZeroWrap/MIN", run(chainZero(), Long.MIN_VALUE),
        Long.MIN_VALUE);
    exact("plusZeroOneWrap/MAX", run(plusZeroOne(), Long.MAX_VALUE),
        Long.MIN_VALUE);
    exact("plusZeroOneWrap/MIN", run(plusZeroOne(), Long.MIN_VALUE),
        Long.MIN_VALUE + 1);
    long w1 = up(100000, W43Slice20Driver::addZeroOne, 41L)
        + up(7, W43Slice20Driver::addZeroOne, Long.MIN_VALUE)
        + up(3, W43Slice20Driver::addZeroOne, Long.MAX_VALUE);
    long w2 = loopSum(100000, W43Slice20Driver::mergeZero)
        + mergeZero(Long.MIN_VALUE) + mergeZero(Long.MAX_VALUE);
    LongOp fp = W43Slice20Driver::mergeZero;
    long w3 = composeN(1000, W43Slice20Driver::chainZ).apply(0L)
        + composeN(5, W43Slice20Driver::chainZ).apply(Long.MIN_VALUE)
        + composeN(3, W43Slice20Driver::chainZ).apply(Long.MAX_VALUE);
    LongOp fp2 = x -> mergeZero(mergeZero(x));
    long w4 = twice(fp, 41L) + twice(fp2, 41L)
        + twice(W43Slice20Driver::minMin, 41L)
        + twice(W43Slice20Driver::chainZ, 41L)
        + twice(W43Slice20Driver::sharedZ, 41L)
        + twice(W43Slice20Driver::zeroId, 41L)
        + twice(fp, Long.MAX_VALUE) + twice(fp, Long.MIN_VALUE);
    long w5 = up(50000, W43Slice20Driver::minMin, 41L)
        + up(7, W43Slice20Driver::minMin, Long.MIN_VALUE)
        + up(3, W43Slice20Driver::minMin, Long.MAX_VALUE)
        + loopSum(50000, W43Slice20Driver::chainZ)
        + composeN(500, W43Slice20Driver::sharedZ).apply(1L)
        + sharedZ(Long.MIN_VALUE) + sharedZ(Long.MAX_VALUE)
        + run(constZero(), 0L) + run(foldZero(), 0L);
    long w6 = branchSum(100000) + branch(Long.MIN_VALUE)
        + branch(Long.MAX_VALUE) + twice(W43Slice20Driver::branch, 41L)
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

  private static IrV0.IrFunc constZero() {
    IrV0.Builder b = new IrV0.Builder();
    b.param(0);
    return b.finish("constZero", b.constI64(0L));
  }

  private static IrV0.IrFunc constOne() {
    IrV0.Builder b = new IrV0.Builder();
    b.param(0);
    return b.finish("constOne", b.constI64(1L));
  }

  private static IrV0.IrFunc foldZero() {
    IrV0.Builder b = new IrV0.Builder();
    b.param(0);
    return b.finish("foldZero",
        b.primAddInt(b.constI64(0L), b.constI64(0L)));
  }

  private static IrV0.IrFunc mergeToZero() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(5L));
    return b.finish("mergeToZero", b.primAddInt(a, b.constI64(-5L)));
  }

  private static IrV0.IrFunc mergeMinMin() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(Long.MIN_VALUE));
    return b.finish("mergeMinMin",
        b.primAddInt(a, b.constI64(Long.MIN_VALUE)));
  }

  private static IrV0.IrFunc plusZeroOne() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a1 = b.primAddInt(p, b.constI64(0L));
    return b.finish("plusZeroOne", b.primAddInt(a1, b.constI64(1L)));
  }

  private static IrV0.IrFunc zeroRoot() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a1 = b.primAddInt(b.constI64(0L), p);
    return b.finish("zeroRoot", b.primAddInt(a1, b.constI64(0L)));
  }

  private static IrV0.IrFunc chainZero() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(1L));
    return b.finish("chainZero", b.primAddInt(a, b.constI64(-1L)));
  }

  private static IrV0.IrFunc sharedZero() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int c = b.constI64(0L);
    int a1 = b.primAddInt(p, c);
    return b.finish("sharedZero", b.primAddInt(a1, c));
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

  private static IrV0.IrFunc mergePlus() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int a = b.primAddInt(p, b.constI64(5L));
    return b.finish("mergePlus", b.primAddInt(a, b.constI64(7L)));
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

  private static IrV0.IrFunc foldRoot() {
    IrV0.Builder b = new IrV0.Builder();
    b.param(0);
    return b.finish("foldRoot",
        b.primAddInt(b.constI64(5L), b.constI64(7L)));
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
    ClassDesc cd = ClassDesc.of("S20" + tag);
    byte[] bytes = IrBodyEmitter.emitClass(f, cd, "op");
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      System.err.println("FAIL verify " + tag);
      System.exit(1);
    }
    Files.write(outdir.resolve("S20" + tag + ".class"), bytes);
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
        f, ClassDesc.of("S20run" + f.name()), "op");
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

  private static long addZeroOne(long x) throws Throwable {
    return (long) AZO.invokeExact(x);
  }

  private static long mergeZero(long x) throws Throwable {
    return (long) MZ.invokeExact(x);
  }

  private static long minMin(long x) throws Throwable {
    return (long) MM.invokeExact(x);
  }

  private static long chainZ(long x) throws Throwable {
    return (long) CZ.invokeExact(x);
  }

  private static long sharedZ(long x) throws Throwable {
    return (long) SZ.invokeExact(x);
  }

  private static long zeroId(long x) throws Throwable {
    return (long) ZI.invokeExact(x);
  }

  private static long branch(long x) throws Throwable {
    return ((x & 1L) == 0L) ? mergeZero(x) : chainZ(x);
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
    probeBody("bodyNullFunc", null);
    probeBody("bodyUnknown", unknown);
    try {
      IrV0.Builder okb = new IrV0.Builder();
      int okp = okb.param(0);
      IrV0.IrFunc okf = okb.finish("ok", okb.primAddInt(okp, okb.constI64(1L)));
      IrBodyEmitter.emitBody(null, okf);
      System.err.println("FAIL bodyNullCb accepted");
      System.exit(1);
    } catch (IrV0.Refused expected) {
      System.err.println("ok bodyNullCb");
    }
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
      ClassDesc cd = ClassDesc.of("S20refuse" + tag);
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

  private static void probeBody(String tag, IrV0.IrFunc func) {
    try {
      ClassDesc cd = ClassDesc.of("S20refuse" + tag);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("m",
          java.lang.constant.MethodTypeDesc.of(
              java.lang.constant.ConstantDescs.CD_long,
              java.lang.constant.ConstantDescs.CD_long),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> IrBodyEmitter.emitBody(cb, func)));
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

addZeroOne :: Int -> Int
addZeroOne x = (x + 0) + 1

mergeZero :: Int -> Int
mergeZero x = (x + 5) + (-5)

minMin :: Int -> Int
minMin x = (x + minBound) + minBound

chainZero :: Int -> Int
chainZero x = (x + 1) + (-1)

sharedZero :: Int -> Int
sharedZero x = (x + 0) + 0

zeroId :: Int -> Int
zeroId x = (0 + x) + 0

constZero :: Int -> Int
constZero _ = 0

foldZeroH :: Int -> Int
foldZeroH _ = 0 + 0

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

branch :: Int -> Int
branch i
  | even i = mergeZero i
  | otherwise = chainZero i

branchSum :: Int -> Int
branchSum n = foldl' (+) 0 (map branch [0 .. n - 1])

data Dir = L | C | R deriving (Enum, Bounded)

dirOf :: Int -> Dir
dirOf k = toEnum (k `mod` 3)

dirSum :: Int -> Int
dirSum n = foldl' (+) 0 (take n (map (val . dirOf) [0 ..]))
  where
    val L = 1
    val C = 2
    val R = 3

w1, w2, w3, w4, w5, w6 :: Int
w1 = up 100000 addZeroOne 41 + up 7 addZeroOne minBound
  + up 3 addZeroOne maxBound
w2 = loopFold 100000 mergeZero + mergeZero minBound + mergeZero maxBound
w3 = applyN 1000 chainZero 0 + applyN 5 chainZero minBound
  + applyN 3 chainZero maxBound
w4 = twice mergeZero 41 + twice (mergeZero . mergeZero) 41
  + twice minMin 41 + twice chainZero 41
  + twice sharedZero 41 + twice zeroId 41
  + twice mergeZero maxBound + twice mergeZero minBound
w5 = up 50000 minMin 41 + up 7 minMin minBound
  + up 3 minMin maxBound + loopFold 50000 chainZero
  + applyN 500 sharedZero 1 + sharedZero minBound
  + sharedZero maxBound + constZero 0 + foldZeroH 0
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
class Slice20StaticShape(unittest.TestCase):
    """Positive (+): the canonical zero-loader shape exists with its pins."""

    BANNED_NAMES = (
        "nofib", "NoFib", "benchmark", "Benchmark",
        "getName()", "foldPlus", "foldChain", "foldWrap",
        "foldNeg", "foldShared", "foldRoot", "plusOne",
        "mergePlus", "mergeLeft", "mergeRight", "mergeChain",
        "mergeWrap", "mergeNeg", "mergeShared",
        "identPlus", "identChain", "identShared", "identRoot",
        "identZero", "applySucc", "chain3", "longchain", "diamond",
        "constZero", "constOne", "foldZero", "mergeToZero",
        "mergeMinMin", "plusZeroOne", "zeroRoot", "chainZero",
        "sharedZero",
        "word-bitops", "divmod", "bernoulli", "sieve",
        "fusion",
    )

    def test_loader_exists_and_dispatches_on_zero_only(self) -> None:
        # Regression core: the pre-fix emitter called cb.ldc(long) at
        # every worker load site (ldc2_w even for 0L). The canonical
        # loader exists, sends 0L to lconst_0, and routes every other
        # value to the reference ldc. Fails pre-fix (no ldcLong at
        # all).
        helper = _loader_body()
        self.assertIn("private static void ldcLong(", helper)
        self.assertIn("if (v == 0L) {", helper)
        self.assertIn("cb.lconst_0();", helper)
        self.assertIn("cb.ldc(v);", helper)
        eqs = re.findall(r"== (-?\d+)L?\b", helper)
        self.assertEqual(eqs, ["0"],
                         f"loader compares more than zero: {eqs}")
        self.assertNotIn(".imm()", helper)

    def test_all_worker_loads_route_via_loader(self) -> None:
        # Every worker long-constant site -- body def, body root
        # (const, folded, merged), inline def, forwarded
        # materialization (leaf, folded, merged) -- routes through the
        # loader; the only bare cb.ldc left is the loader's own
        # reference else-branch. Fails pre-fix (eleven bare sites).
        text = _emitter_src()
        self.assertEqual(text.count("cb.ldc("), 1,
                         "bare worker ldc sites remain")
        self.assertGreaterEqual(text.count("ldcLong(cb,"), 9,
                                "loader call sites missing")
        for token in (
            "ldcLong(cb, n.imm());",
            "ldcLong(cb, merged[0]);",
            "ldcLong(cb, root.imm());",
            "ldcLong(cb, lhs.imm() + rhs.imm());",
        ):
            with self.subTest(token=token):
                self.assertIn(token, text, token)

    def test_emit_paths_dispatch_no_immediates(self) -> None:
        # INV-QUAL-006: the emission paths still dispatch on opcodes,
        # use counts, and the fold predicates only -- no immediate,
        # benchmark, symbol, or workload constant participates. The
        # single zero comparison lives in the loader (checked above),
        # never in the dispatch.
        for body in (_emit_body_src(), _emit_inline_body(),
                     _emit_value_body(), _loader_body()):
            eqs = re.findall(r"\.imm\(\) == (-?\d+)L?", body)
            self.assertEqual(eqs, [],
                             f"dispatch compares immediates: {eqs}")
        for body in (_emit_body_src(), _emit_inline_body(),
                     _emit_value_body(), _loader_body()):
            for token in self.BANNED_NAMES:
                with self.subTest(token=token):
                    self.assertNotIn(token, body, token)

    def test_fold_priority_intact(self) -> None:
        # The slice-12/14/16 fold priority is unchanged: const+const
        # first, identity second, chained-constant merge third, at the
        # root, the resident def site, and the forwarded materializer.
        # The body checks the order inside the root arm (the def loop
        # carries identity/merge but no const+const fold of its own).
        body = _emit_body_src()
        root_at = body.index(
            "IrV0.Node root = func.nodes().get(func.root());")
        tail = body[root_at:]
        fold_at = tail.index("ldcLong(cb, lhs.imm() + rhs.imm());")
        ident_at = tail.index("int surviving = identityOther(func, ops);")
        merge_at = tail.index("int mergedFrom = mergeOther(")
        self.assertLess(fold_at, ident_at)
        self.assertLess(ident_at, merge_at)
        value = _emit_value_body()
        fold_at = value.index("ldcLong(cb, lhs.imm() + rhs.imm());")
        ident_at = value.index("int surviving = identityOther(func, ops);")
        merge_at = value.index("int mergedFrom = mergeOther(")
        self.assertLess(fold_at, ident_at)
        self.assertLess(ident_at, merge_at)
        inline = _emit_inline_body()
        ident_at = inline.index("int surviving = identityOther(func, ops);")
        merge_at = inline.index("int mergedFrom = mergeOther(")
        self.assertLess(ident_at, merge_at)
        self.assertIn("cb.ladd();", inline)
        self.assertIn("cb.lstore(slot[i]);", inline)

    def test_inline_contract_intact(self) -> None:
        # The inlining path is byte-identical in contract: exactly one
        # caller-allocated slot per node in index order (forwarded
        # leaves included), the caller's result slot returned, the
        # reference +# emitter for both-resident operands.
        body = _emit_inline_body()
        self.assertIn("slot[i] = allocateWordLocal.getAsInt();", body)
        alloc_at = body.index("slot[i] = allocateWordLocal.getAsInt();")
        uses_at = body.index("int[] uses = new int[size];")
        self.assertLess(alloc_at, uses_at)
        self.assertIn("return slot[func.root()];", body)
        self.assertIn("Primops.Emitter add = new IntFamily().emitters().get", body)
        self.assertIn("add.emit(cb, new int[] {slot[ops[0]], slot[ops[1]]},",
                      body)
        self.assertIn("validate(func);", body)

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the slice adds no system properties, CLI flags,
        # or environment reads to the touched file.
        text = _emitter_src()
        for token in ("getProperty", "getenv", "-Dghcjvm", "System.getProperty"):
            self.assertNotIn(token, text, token)

    def test_neighbor_quotrem_pins_hold(self) -> None:
        # Pinned out-of-scope boundary: the signed quotRemInt#/narrow
        # pairs keep their single ldiv/lrem instructions.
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


class Slice20DriverMixin:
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
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice20-"))
        cls.driver_classes, cls.driver_emit = _build_driver(work, compiler)
        assert cls.driver_classes is not None and cls.driver_emit is not None
        proc = _run_driver(cls.driver_classes, cls.driver_emit, compiler)
        if proc.returncode != 0:
            raise AssertionError(
                f"driver failed rc={proc.returncode}\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}"
            )
        for tag in ZERO_TAGS + NEIGHBOR_TAGS:
            path = cls.driver_emit / f"S20{tag}.class"
            if not path.is_file():
                raise AssertionError(f"driver emitted no S20{tag}.class")
        cls.driver_proc = proc


class Slice20BytecodeMetrics(Slice20DriverMixin, unittest.TestCase):
    """Positive (+): every zero load is lconst_0; the 1L lane is intact."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _table(self, tag: str) -> dict[str, int]:
        assert self.driver_emit is not None
        return _parse_code_lengths(
            (self.driver_emit / f"S20{tag}.class").read_bytes()
        )

    def _op_section(self, tag: str) -> str:
        assert self.driver_emit is not None
        dump = _javap_op(self.driver_emit, "S20" + tag)
        if dump is None:
            self.skipTest("needs a JDK (javap) plus emitted classes")
        assert dump is not None
        lines = dump.splitlines()
        for idx, line in enumerate(lines):
            if "static long op(long)" in line:
                return "\n".join(lines[idx:])
        raise AssertionError(f"op missing from javap of S20{tag}")

    def test_const0_code_length(self) -> None:
        # Bare 0L root: pre-fix ldc2_w + lreturn (plus the unused-param
        # spill) at 6 B, post-fix lconst_0 at 4 B (fails pre-fix).
        table = self._table("const0")
        self.assertEqual(table["op(J)J"], CONST0_LEN,
                         f"const0 op={table['op(J)J']}B want {CONST0_LEN}B")

    def test_foldzero_code_length(self) -> None:
        # Both-constant 0 + 0 folds through the loader: pre-fix 6 B,
        # post-fix 4 B (fails pre-fix).
        table = self._table("foldZero")
        self.assertEqual(table["op(J)J"], FOLDZERO_LEN,
                         f"foldZero op={table['op(J)J']}B want {FOLDZERO_LEN}B")

    def test_mergetozero_code_length(self) -> None:
        # Chained merge computing to zero ((x + 5) + -5): pre-fix 6 B,
        # post-fix 4 B (fails pre-fix).
        table = self._table("mergeToZero")
        self.assertEqual(table["op(J)J"], MERGETOZERO_LEN,
                         f"mergeToZero op={table['op(J)J']}B want "
                         f"{MERGETOZERO_LEN}B")

    def test_mergeminmin_code_length(self) -> None:
        # Wraparound merge to zero ((x + MIN) + MIN == x): both MIN
        # literals vanish into the wrapped zero (the merge consumes
        # the inner add entirely), leaving lload plus lconst_0:
        # pre-fix 6 B, post-fix 4 B (fails pre-fix).
        table = self._table("mergeMinMin")
        self.assertEqual(table["op(J)J"], MERGEMINMIN_LEN,
                         f"mergeMinMin op={table['op(J)J']}B want "
                         f"{MERGEMINMIN_LEN}B")

    def test_chainzero_code_length(self) -> None:
        # Chained merge consuming the 1L lane ((x + 1) + -1): the 1l
        # and -1l vanish into the merged zero: pre-fix 6 B, post-fix
        # 4 B (fails pre-fix).
        table = self._table("chainZero")
        self.assertEqual(table["op(J)J"], CHAINZERO_LEN,
                         f"chainZero op={table['op(J)J']}B want "
                         f"{CHAINZERO_LEN}B")

    def test_sharedzero_code_length(self) -> None:
        # Multi-use zero keeps its resident spill (residency intact)
        # while the spilled constant goes lconst_0: pre-fix 7 B,
        # post-fix 5 B (fails pre-fix).
        table = self._table("sharedZero")
        self.assertEqual(table["op(J)J"], SHAREDZERO_LEN,
                         f"sharedZero op={table['op(J)J']}B want "
                         f"{SHAREDZERO_LEN}B")

    def test_const1_unchanged(self) -> None:
        # Deferred-scope guard: bare 1L root keeps its ldc2_w at 6 B.
        # Canonicalizing it is a later re-baselining slice.
        table = self._table("const1")
        self.assertEqual(table["op(J)J"], CONST1_LEN,
                         f"const1 op={table['op(J)J']}B want {CONST1_LEN}B")

    def test_pluszeroone_unchanged(self) -> None:
        # Deferred-scope guard: (x + 0) + 1 merges to x plus ldc2_w 1
        # at 6 B -- identity plus the untouched 1L lane.
        table = self._table("plusZeroOne")
        self.assertEqual(table["op(J)J"], PLUSZEROONE_LEN,
                         f"plusZeroOne op={table['op(J)J']}B want "
                         f"{PLUSZEROONE_LEN}B")

    def test_zeroot_bare_return(self) -> None:
        # Double identity (0 + x) + 0 returns the argument directly:
        # 2 B, no constant load at all.
        table = self._table("zeroRoot")
        self.assertEqual(table["op(J)J"], ZEROOT_LEN,
                         f"zeroRoot op={table['op(J)J']}B want {ZEROOT_LEN}B")

    def test_neighbor_pins_intact(self) -> None:
        # Slice-18 budget byte-identical: no zero load hides in these
        # streams, and the 1L lane is untouched.
        want = {
            "plusOne": PLUSONE_LEN, "chain": CHAIN_LEN,
            "chain3": CHAIN3_LEN, "mergePlus": MERGEPLUS_LEN,
            "identity": IDENTITY_LEN, "foldRoot": FOLDROOT_LEN,
            "mergeShared": MERGESHARED_LEN, "longchain": LONGCHAIN_LEN,
        }
        for tag, length in want.items():
            with self.subTest(tag=tag):
                self.assertEqual(self._table(tag)["op(J)J"], length)

    def test_javap_const0_lconst(self) -> None:
        # One lconst_0, the unused-param spill, no ldc at all.
        section = self._op_section("const0")
        self.assertIn("lconst_0", section)
        self.assertNotIn("ldc", section)
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("ladd"), 0)
        self.assertEqual(section.count("lstore"), 1)

    def test_javap_const1_keeps_ldc(self) -> None:
        # Deferred scope visible in the stream: ldc2_w 1l, no lconst.
        section = self._op_section("const1")
        self.assertIn("long 1l", section)
        self.assertNotIn("lconst", section)
        self.assertEqual(section.count("ladd"), 0)
        self.assertEqual(section.count("lstore"), 1)

    def test_javap_foldzero_lconst(self) -> None:
        # The folded 0 + 0 is one lconst_0: no ldc, one spill.
        section = self._op_section("foldZero")
        self.assertIn("lconst_0", section)
        self.assertNotIn("ldc", section)
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("ladd"), 0)
        self.assertEqual(section.count("lstore"), 1)

    def test_javap_mergetozero_lconst(self) -> None:
        # The merged 5 + -5 is one lconst_0, returned directly: one
        # ladd, no store, no consumed literal left.
        section = self._op_section("mergeToZero")
        self.assertIn("lconst_0", section)
        self.assertNotIn("long 0l", section)
        self.assertNotIn("long 5l", section)
        self.assertNotIn("long -5l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_mergeminmin_wrapped_zero(self) -> None:
        # Both MIN literals vanish into the wrapped zero: one
        # lconst_0, one ladd, no store, no MIN and no zero literal.
        section = self._op_section("mergeMinMin")
        self.assertIn("lconst_0", section)
        self.assertNotIn("long -9223372036854775808l", section)
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_pluszeroone_keeps_ldc(self) -> None:
        # Identity plus the untouched 1L lane: ldc2_w 1l, no lconst,
        # one ladd, no store.
        section = self._op_section("plusZeroOne")
        self.assertIn("long 1l", section)
        self.assertNotIn("lconst", section)
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_zeroot_bare_return(self) -> None:
        # Double identity is lload/lreturn: no constant, no ladd, no
        # store.
        section = self._op_section("zeroRoot")
        self.assertIn("lreturn", section)
        self.assertNotIn("ldc", section)
        self.assertNotIn("lconst", section)
        self.assertEqual(section.count("ladd"), 0)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_chainzero_lconst(self) -> None:
        # The merged 1 + -1 is one lconst_0: both consumed literals
        # gone, one ladd, no store.
        section = self._op_section("chainZero")
        self.assertIn("lconst_0", section)
        self.assertNotIn("long 0l", section)
        self.assertNotIn("long 1l", section)
        self.assertNotIn("long -1l", section)
        self.assertEqual(section.count("ladd"), 1)
        self.assertEqual(section.count("lstore"), 0)

    def test_javap_sharedzero_spill_kept(self) -> None:
        # The multi-use zero keeps its one resident spill (lconst_0
        # plus one store) while the twice-identity-folded root returns
        # the argument: no ladd, no zero literal.
        section = self._op_section("sharedZero")
        self.assertIn("lconst_0", section)
        self.assertNotIn("long 0l", section)
        self.assertEqual(section.count("ladd"), 0)
        self.assertEqual(section.count("lstore"), 1)

    def test_javap_neighbors_keep_ldc(self) -> None:
        # The 1L lane is untouched on the busiest shapes: plusOne and
        # chain3 still stream ldc2_w 1l with no lconst anywhere.
        for tag in ("plusOne", "chain3"):
            with self.subTest(tag=tag):
                section = self._op_section(tag)
                self.assertIn("long 1l", section)
                self.assertNotIn("lconst", section)

    def test_exact_small_values_live(self) -> None:
        # The driver checks exact values internally over the boundary
        # set plus MAX/MIN wraparound edges and refuses nonzero;
        # reaching here means they held.
        assert self.driver_proc is not None
        self.assertEqual(self.driver_proc.returncode, 0)
        self.assertIn("ok driver done", self.driver_proc.stderr)


class Slice20WorkloadOracle(Slice20DriverMixin, unittest.TestCase):
    """Positive (+): zero workers match native GHC 9.14 exactly."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _ghc_stdout(self) -> str:
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest("needs the native GHC 9.14 oracle")
        assert ghc is not None
        assert self.driver_classes is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice20-ghc-"))
        src = work / "Slice20Workload.hs"
        src.write_text(HASKELL_SRC, encoding="utf-8")
        binary = work / "w20oracle"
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
        # General zero-heavy Haskell programs agree byte-for-byte with
        # the native 9.14 oracle, including wraparound at
        # minBound/maxBound (minMin is the identity through a wrapped
        # zero): recursion (W1), tight loops (W2), closure composition
        # (W3), twice/branch dispatch across worker shapes (W4),
        # chained and shared workers under recursion/loops/composition
        # (W5), and case dispatch plus ADT folds (W6).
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
        # fastRuntime (same headless-verifier gate as slices 7/18).
        assert self.driver_classes is not None
        assert self.driver_emit is not None
        compiler = _built_compiler()
        assert compiler is not None
        proc = _run_driver(self.driver_classes, self.driver_emit,
                           compiler, fast=True)
        self.assertEqual(proc.returncode, 0, f"stderr={proc.stderr}")
        assert self.driver_proc is not None
        self.assertEqual(proc.stdout, self.driver_proc.stdout)


class Slice20GatesIntact(Slice20DriverMixin, unittest.TestCase):
    """Negative (-): refusals and malformed inputs fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_refusal_probes_all_ok(self) -> None:
        # Two params, unknown opcode, forward reference, null function
        # and body, malformed transports, node cap, and blank name all
        # refuse through both paths (fail closed, never a partial
        # class).
        assert self.driver_proc is not None
        for token in ("ok twoParams", "ok unknownOpcode", "ok forwardRef",
                      "ok nullFunc", "ok bodyNullFunc", "ok bodyUnknown",
                      "ok bodyNullCb", "ok transport-empty",
                      "ok transport-badHead", "ok transport-exampleplus",
                      "ok nodeCap", "ok blankName", "ok refusals"):
            with self.subTest(token=token):
                self.assertIn(token, self.driver_proc.stderr, token)

    def test_truncated_class_refused(self) -> None:
        assert self.driver_emit is not None
        raw = (self.driver_emit / "S20mergeToZero.class").read_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"definitely not a class file........")

    def test_missing_method_measures_absent(self) -> None:
        # A missing method measures absent, never a crash or bogus zero.
        assert self.driver_emit is not None
        table = _parse_code_lengths(
            (self.driver_emit / "S20mergeToZero.class").read_bytes()
        )
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("op(I)I"))

    def test_zero_streams_carry_no_zero_literal(self) -> None:
        # The canonicalization is complete: no zero-lane stream keeps
        # a long 0l literal behind (every 0L became lconst_0).
        assert self.driver_emit is not None
        for tag in ("const0", "foldZero", "mergeToZero", "mergeMinMin",
                    "chainZero", "sharedZero"):
            with self.subTest(tag=tag):
                raw = (self.driver_emit / f"S20{tag}.class").read_bytes()
                self.assertNotIn(b"\x00\x00\x00\x00\x00\x00\x00\x00", raw)

    def test_one_lane_keeps_its_literal(self) -> None:
        # The deferred 1L lane is untouched: the 1L streams still carry
        # their constant-pool literal (a later slice re-baselines it).
        assert self.driver_emit is not None
        for tag in ("const1", "plusZeroOne", "plusOne", "chain3"):
            with self.subTest(tag=tag):
                raw = (self.driver_emit / f"S20{tag}.class").read_bytes()
                self.assertIn(b"\x00\x00\x00\x00\x00\x00\x00\x01", raw)


class Slice20RegressionBudget(Slice20DriverMixin, unittest.TestCase):
    """Regression: bare worker ldc sites are gone, pins intact."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_loader_displaces_bare_ldc(self) -> None:
        # The pre-fix emitter called cb.ldc(long) at every constant
        # load (eleven bare sites: ten worker loads plus the demo
        # main). Post-fix exactly one remains: the loader's own
        # reference else-branch.
        text = _emitter_src()
        self.assertIn("private static void ldcLong(", text)
        self.assertEqual(text.count("cb.ldc("), 1)
        self.assertIn("cb.ldc(v);", text)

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

