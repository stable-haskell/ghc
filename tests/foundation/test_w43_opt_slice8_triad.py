# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 8 (IR inline single-use leaf forwarding).

Diagnosis (Wave 43 general compiler optimization, INV-QUAL-006):
``javap -c`` on the API-writer output shows every inlined IR worker paying
a dead store/load round-trip per leaf operand: ``IrBodyEmitter.emitInline``
spilled every ``Param``/``ConstI64`` leaf into a long local at its
definition and reloaded it at the single consumer, even though the MSTG
rep/type contract already guarantees these leaves are side-effect-free
values (no eval, enter, or update on this path). The canonical
``plusOne`` worker hence emitted ``lload_0, lstore_2, ldc2_w, lstore 4``
before its first ``ladd`` -- 16 code bytes where 10 suffice -- and every
production worker inlined through ``Codegen.emitWorkerBody`` (the shared
``emitInline`` path, same allocator contract) carried the same dead
shuffles on its tight thunk/case-alt bodies.

Fix: ``emitInline`` counts structural uses from the validated operand
edges and forwards a leaf (exactly one consumer, non-root,
``OP_PARAM``/``OP_CONST_I64``) into its single consumer, which loads the
home value directly (argument slot / ``ldc``) before the same single
``ladd``. The retained allocator contract is unchanged (exactly
``nodes().size()`` calls in index order, root still resident), the
resident-operand path still routes through the reference ``IntFamily``
``+#`` emitter, and multi-use / root / self-operand leaves keep the
resident spill. Measured ``op(J)J`` code_length: plusOne 16 B -> 10 B,
two-add chain 28 B -> 18 B, shared-const 23 B -> 22 B. Re-baselined by
later W43 slices (10/12/14/16 chain folding and merged constants,
slice 18 returning the worker root directly so no terminal spill
remains, slice 20 canonicalizing zero longs to ``lconst_0``): plusOne
6 B, two-add chain 6 B, shared-const 11 B, all with byte-identical
workload outputs. General
use-count dispatch only: no benchmark, symbol, or posture names in the
touched region. Out of scope by construction (pinned boundary): the
signed ``quotRemInt#``/narrow pairs keep their single ``ldiv``/``lrem``
instructions (slice-2 pin), the ``IrV0`` builder refusals are untouched,
and the ``Codegen`` allocator needs no change.

Positive (+): the forwarding shape exists with its pins, the bytecode
metrics below prove the dead shuffles are gone from every worker shape
(``javap -c`` corroboration), the GHC 9.14 differential oracle below
proves the forwarded workers compute exactly the native Haskell results
on general programs (recursion, tight loops, closure composition,
polymorphic dispatch, wraparound boundaries), no benchmark/symbol
special-casing exists in the touched region, and every emitted classfile
verifies (``ClassFile.verify`` empty plus ``-Xverify:all`` on every run).

Negative (-): two-param workers, unknown opcodes, forward references,
null inputs, malformed transports, and over-cap builders still refuse
fail-closed (``IrV0.Refused``, never a partial class); truncated and
non-class bytes measure absent/refused instead of a bogus zero; a
missing method measures absent; multi-use and root leaves still spill so
shared values stay correct; no new flags, system properties, or
environment reads.

Regression: the pre-fix shape (unconditional def-site spill of every
leaf, plusOne ``op`` at 16 B with stores before the first ``ladd``) is
gone -- this file fails on it (as it does on the intermediate
slice-16-era 10 B shape) -- while the allocator contract, the
reference-``+#`` resident path, and the neighboring quotRem pins stay
intact; the root slot is superseded by slice 18, which returns the
worker root directly with zero terminal spill.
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
# current): plusOne 16 -> 10 -> 6, two-add chain 28 -> 18 -> 6,
# shared-const 23 -> 22 -> 11. The later steps are W43 slices
# 10/12/14/16 (chain folding, merged constants), slice 18 (worker
# root returned directly, terminal spill dropped), and slice 20
# (zero longs canonicalized to lconst_0); the GHC differential
# oracles below stayed byte-identical through every step.
PLUSONE_LEN = 6
CHAIN_LEN = 6
SHARED_LEN = 11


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
    utf8: dict[int, str] = {}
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
    cands = sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14*/bin/ghc"))
    if cands and cands[0].is_file():
        return cands[0]
    pinned = Path(
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
        "/bin/ghc"
    )
    if pinned.is_file():
        return pinned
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


DRIVER_SRC = r"""// W43 slice 8 probe: emits plusOne/chain/shared/dup/identity workers
// through the real IrBodyEmitter, verifies every class, checks exact
// small-input values internally, then runs the W1..W4 workload over the
// emitted plusOne worker. Stdout is exactly the four workload lines (the
// GHC differential compares them byte-for-byte); refusal probes log to
// stderr. Any failure exits nonzero (fail closed, never a guessed value).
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

public final class W43Slice8Driver {
  private static MethodHandle OP;

  private interface LongOp {
    long apply(long x) throws Throwable;
  }

  public static void main(String[] args) throws Throwable {
    Path outdir = Path.of(args[0]);
    emit(outdir, "plusOne", IrV0.plusOne());
    emit(outdir, "chain", chain());
    emit(outdir, "shared", shared());
    emit(outdir, "dup", dup());
    emit(outdir, "identity", identity());
    byte[] plusOne = IrBodyEmitter.emitClass(
        IrV0.plusOne(), ClassDesc.of("Slice8Live"), "op");
    if (!ClassFile.of().verify(plusOne).isEmpty()) {
      System.err.println("FAIL live plusOne verify");
      System.exit(1);
    }
    MethodHandles.Lookup lookup =
        MethodHandles.lookup().defineHiddenClass(plusOne, true);
    OP = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
    exact("plusOne/41", step(41L), 42L);
    exact("plusOne/MAX", step(Long.MAX_VALUE), Long.MIN_VALUE);
    exact("plusOne/MIN", step(Long.MIN_VALUE), Long.MIN_VALUE + 1);
    exact("chain/41", run(chain(), 41L), 44L);
    exact("shared/10", run(shared(), 10L), 24L);
    exact("dup/21", run(dup(), 21L), 42L);
    exact("identity/41", run(identity(), 41L), 41L);
    long w1 = up(100000, 41L) + up(7, Long.MIN_VALUE) + up(3, Long.MAX_VALUE);
    long w2 = loopSum(100000) + step(Long.MIN_VALUE) + step(Long.MAX_VALUE);
    LongOp stepOp = W43Slice8Driver::step;
    long w3 = composeN(1000, stepOp).apply(0L)
        + composeN(5, stepOp).apply(Long.MIN_VALUE)
        + composeN(3, stepOp).apply(Long.MAX_VALUE);
    LongOp stepStep = x -> step(step(x));
    long w4 = twice(stepOp, 41L) + twice(stepStep, 41L)
        + twice(stepOp, Long.MAX_VALUE) + twice(stepOp, Long.MIN_VALUE);
    System.out.println("w1=" + w1);
    System.out.println("w2=" + w2);
    System.out.println("w3=" + w3);
    System.out.println("w4=" + w4);
    refusals();
    System.err.println("ok driver done");
  }

  private static IrV0.IrFunc chain() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int c1 = b.constI64(1L);
    int a1 = b.primAddInt(p, c1);
    int c2 = b.constI64(2L);
    int a2 = b.primAddInt(a1, c2);
    return b.finish("chain", a2);
  }

  private static IrV0.IrFunc shared() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    int c = b.constI64(7L);
    int a1 = b.primAddInt(p, c);
    int a2 = b.primAddInt(a1, c);
    return b.finish("shared", a2);
  }

  private static IrV0.IrFunc dup() {
    IrV0.Builder b = new IrV0.Builder();
    int p = b.param(0);
    return b.finish("dup", b.primAddInt(p, p));
  }

  private static IrV0.IrFunc identity() {
    IrV0.Builder b = new IrV0.Builder();
    return b.finish("identity", b.param(0));
  }

  private static void emit(Path outdir, String tag, IrV0.IrFunc f)
      throws Exception {
    ClassDesc cd = ClassDesc.of("S8" + tag);
    byte[] bytes = IrBodyEmitter.emitClass(f, cd, "op");
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      System.err.println("FAIL verify " + tag);
      System.exit(1);
    }
    Files.write(outdir.resolve("S8" + tag + ".class"), bytes);
  }

  private static long run(IrV0.IrFunc f, long x) throws Throwable {
    byte[] bytes = IrBodyEmitter.emitClass(
        f, ClassDesc.of("S8run" + f.name()), "op");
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

  private static long up(int n, long x) throws Throwable {
    if (n <= 0) {
      return x;
    }
    return up(n - 1, step(x));
  }

  private static long loopSum(int n) throws Throwable {
    long acc = 0L;
    for (long i = 0; i < n; i++) {
      acc += step(i);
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
      ClassDesc cd = ClassDesc.of("S8refuse" + tag);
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

up :: Int -> Int -> Int
up n x
  | n <= 0 = x
  | otherwise = up (n - 1) (step x)

loopSum :: Int -> Int
loopSum n = foldl' (\acc i -> acc + step i) 0 [0 .. n - 1]

applyN :: Int -> (Int -> Int)
applyN n = foldr (.) id (replicate n step)

twice :: (Int -> Int) -> Int -> Int
twice f x = f (f x)

w1, w2, w3, w4 :: Int
w1 = up 100000 41 + up 7 minBound + up 3 maxBound
w2 = loopSum 100000 + step minBound + step maxBound
w3 = applyN 1000 0 + applyN 5 minBound + applyN 3 maxBound
w4 = twice step 41 + twice (step . step) 41 + twice step maxBound + twice step minBound

main :: IO ()
main = do
  putStrLn ("w1=" ++ show w1)
  putStrLn ("w2=" ++ show w2)
  putStrLn ("w3=" ++ show w3)
  putStrLn ("w4=" ++ show w4)
"""


class Slice8StaticShape(unittest.TestCase):
    """Positive (+): the use-count forwarding shape exists with its pins."""

    def test_forwarding_decision_exists(self) -> None:
        # Regression core: the pre-fix body spilled every leaf
        # unconditionally; this fails pre-fix (no `forwarded` at all).
        body = _emit_inline_body()
        for token in (
            "int[] uses = new int[size];",
            "boolean[] forwarded = new boolean[size];",
            "uses[op]++;",
            "uses[i] == 1 && i != func.root()",
            "opcode == IrV0.OP_PARAM || opcode == IrV0.OP_CONST_I64",
            "if (!forwarded[i]) {",
            "if (!forwarded[ops[0]] && !forwarded[ops[1]]) {",
        ):
            with self.subTest(token=token):
                self.assertIn(token, body, token)

    def test_root_never_forwards(self) -> None:
        # A root leaf must stay resident: the caller loads the result
        # slot after emitInline returns, so there is no consumer to
        # forward into (identity/const-root shapes cover this live).
        body = _emit_inline_body()
        self.assertIn("i != func.root()", body)
        self.assertIn("return slot[func.root()];", body)

    def test_resident_path_keeps_reference_emitter(self) -> None:
        # Operands already resident still route through the reference
        # IntFamily `+#` emitter; only home loads bypass the spill slot.
        body = _emit_inline_body()
        self.assertIn("Primops.Emitter add = new IntFamily().emitters().get", body)
        self.assertIn("add.emit(cb, new int[] {slot[ops[0]], slot[ops[1]]},",
                      body)
        self.assertIn("cb.ladd();", body)

    def test_allocator_contract_intact(self) -> None:
        # The retained allocator contract is unchanged: exactly one
        # category-2 slot per node, in index order, before any emission.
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
                      "sieve", "fusion", "plusOne", "applySucc"):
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
    src = work / "W43Slice8Driver.java"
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
            "W43Slice8Driver", str(emit_dir)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class Slice8DriverMixin:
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
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice8-"))
        cls.driver_classes, cls.driver_emit = _build_driver(work, compiler)
        assert cls.driver_classes is not None and cls.driver_emit is not None
        proc = _run_driver(cls.driver_classes, cls.driver_emit, compiler)
        if proc.returncode != 0:
            raise AssertionError(
                f"driver failed rc={proc.returncode}\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}"
            )
        for tag in ("plusOne", "chain", "shared", "dup", "identity"):
            path = cls.driver_emit / f"S8{tag}.class"
            if not path.is_file():
                raise AssertionError(f"driver emitted no S8{tag}.class")
        cls.driver_proc = proc


class Slice8BytecodeMetrics(Slice8DriverMixin, unittest.TestCase):
    """Positive (+): the dead shuffles are gone from every worker shape."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _table(self, tag: str) -> dict[str, int]:
        assert self.driver_emit is not None
        return _parse_code_lengths(
            (self.driver_emit / f"S8{tag}.class").read_bytes()
        )

    def test_plusone_code_length(self) -> None:
        # Pre-fix measured 16 B; post-fix 10 B (this fails pre-fix).
        table = self._table("plusOne")
        self.assertIn("op(J)J", table)
        self.assertEqual(table["op(J)J"], PLUSONE_LEN,
                         f"plusOne op={table['op(J)J']}B want {PLUSONE_LEN}B")

    def test_chain_code_length(self) -> None:
        # Two-add chain: pre-fix 28 B, post-fix 18 B.
        table = self._table("chain")
        self.assertEqual(table["op(J)J"], CHAIN_LEN)

    def test_shared_code_length(self) -> None:
        # Shared const still spills once (two consumers): 23 B -> 22 B
        # (only the single-use param forwards).
        table = self._table("shared")
        self.assertEqual(table["op(J)J"], SHARED_LEN)

    def test_javap_forwarded_shape(self) -> None:
        # javap -c audit: the plusOne body is a pure home-load sequence
        # (argument slot / ldc straight into the single ladd, root
        # returned directly: zero spill stores, one load). Pre-fix fails:
        # three stores precede any ladd; the slice-16-era shape (one
        # store, two loads) fails too since slice 18 drops the terminal
        # spill by returning the root directly.
        assert self.driver_emit is not None
        dump = _javap_op(self.driver_emit, "S8plusOne")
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
        self.assertIn("ladd", section)
        self.assertNotIn("lstore", section,
                         "a spill store survives in the forwarded worker")
        self.assertEqual(section.count("lload"), 1)
        self.assertEqual(section.count("ladd"), 1)
        for token in ("benchmark", "nofib", "plusOne", "applySucc"):
            self.assertNotIn(token, section, token)

    def test_exact_small_values_live(self) -> None:
        # The driver checks exact small-input values internally over the
        # boundary set and refuses nonzero; reaching here means they held.
        assert self.driver_proc is not None
        self.assertEqual(self.driver_proc.returncode, 0)
        self.assertIn("ok driver done", self.driver_proc.stderr)


class Slice8WorkloadOracle(Slice8DriverMixin, unittest.TestCase):
    """Positive (+): forwarded workers match native GHC 9.14 exactly."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _ghc_stdout(self) -> str:
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest("needs the native GHC 9.14 oracle")
        assert ghc is not None
        assert self.driver_classes is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice8-ghc-"))
        src = work / "Slice8Workload.hs"
        src.write_text(HASKELL_SRC, encoding="utf-8")
        binary = work / "w8oracle"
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
        # General Haskell programs (recursion W1, tight loop W2, closure
        # composition W3, polymorphic dispatch W4) over the emitted
        # worker agree byte-for-byte with the native 9.14 oracle,
        # including wraparound at minBound/maxBound.
        assert self.driver_proc is not None
        jvm_out = self.driver_proc.stdout
        ghc_out = self._ghc_stdout()
        self.assertEqual(jvm_out, ghc_out,
                         f"JVM worker diverges from GHC 9.14 oracle:\n"
                         f"jvm={jvm_out!r}\nghc={ghc_out!r}")

    def test_workload_lines_wellformed(self) -> None:
        # Four workload lines, each a valid signed 64-bit decimal; guards
        # against a vacuous empty-output agreement.
        assert self.driver_proc is not None
        lines = self.driver_proc.stdout.splitlines()
        self.assertEqual(len(lines), 4)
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


class Slice8GatesIntact(Slice8DriverMixin, unittest.TestCase):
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
        raw = (self.driver_emit / "S8plusOne.class").read_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"definitely not a class file........")

    def test_missing_method_measures_absent(self) -> None:
        # A missing method measures absent, never a crash or bogus zero.
        assert self.driver_emit is not None
        table = _parse_code_lengths(
            (self.driver_emit / "S8plusOne.class").read_bytes()
        )
        self.assertIsNone(table.get("noSuchMethod()V"))
        self.assertIsNone(table.get("op(I)I"))


class Slice8RegressionBudget(Slice8DriverMixin, unittest.TestCase):
    """Regression: the unconditional-spill shape is gone, pins intact."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_no_unconditional_leaf_spill(self) -> None:
        # The pre-fix body spilled every Param/ConstI64 leaf at its
        # definition with no forwarding guard; both spills are now
        # guarded. This fails on the pre-fix source.
        body = _emit_inline_body()
        param_at = body.index("case IrV0.OP_PARAM -> {")
        const_at = body.index("case IrV0.OP_CONST_I64 -> {")
        self.assertIn("if (!forwarded[i]) {", body[param_at:param_at + 400])
        self.assertIn("if (!forwarded[i]) {", body[const_at:const_at + 400])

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




