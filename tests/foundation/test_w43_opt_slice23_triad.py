# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 23 (canonical FP/long literal loads).

Diagnosis (Wave 43 general compiler optimization, INV-QUAL-006): every
remaining literal ``m.cb.ldc(...)`` site in ``PureWorkerLowering`` and
``JvmDirectWorkerLowering`` routed unconditional small constants through
the constant pool -- ``CodeBuilder.ldc`` always emits ``ldc``/``ldc_w``
(``ldc2_w`` for longs/doubles), even for ``double`` ``0.0``/``1.0``,
``float`` ``0.0f``/``1.0f``/``2.0f``, ``long`` ``0L``/``1L``, and ``int``
``-1..5``, where the single-byte ``dconst_0``/``dconst_1``,
``fconst_0``/``fconst_1``/``fconst_2``, ``lconst_0``/``lconst_1``, and
``iconst_*`` (no pool entry) suffice. The same held for
``EmitterSupport.unsignedToFloating`` (``ldc(2.0f)``). The sites are
literal loads only (call actuals, ``LitE`` returns, prim-case
scrutinee constants, case-tag/constructor indices, tile-step bounds,
abort-flag stores): no dispatch, masking, or arithmetic changes, and
the pushed values are identical for every program. Matching is purely
by value on ``EmitterSupport`` shared helpers; FP matching is on raw
bits so ``-0.0`` (``0x8000...``) keeps its bit-exact ``ldc`` and its
sign bit (there is no ``dconst``/``fconst`` for ``-0.0``). No
benchmark, symbol, lane, or workload constant participates.

Fix: ``EmitterSupport.pushInt/pushLong/pushDouble/pushFloat``
(+ ``pushDoubleBits``/``pushFloatBits``) canonicalize
``-1..5``/``0L``/``1L``/``+0.0``/``1.0``/``+0.0f``/``1.0f``/``2.0f``
to the single-byte push and fall back to exactly the ``ldc`` the
direct call would have emitted otherwise; all literal ``ldc`` sites
in both lowering files route through them, and
``unsignedToFloating`` emits ``fconst_2`` (``2.0d`` keeps its ``ldc``:
no ``dconst_2`` exists).

Measured over six recursive workers (``Int#``, ``Word#``, ``Float#``,
``Double#``, ``Int64#``, ``Word64#``) pre-fix -> post-fix:
``CodeAttribute.code_length`` 462 -> 442 (x4 int lanes), 464 -> 438
(double), 339 -> 322 (float): -123 B = 190 pool-load bytes removed
(51 ``ldc2_w`` + 5 ``ldc_w`` + 11 ``ldc``) minus 67 single-byte pushes
added. Re-baselined by later W43 lowering work (slice 26 plus
binder-slot aliasing): 442 -> (406, 422, 422, 422) int lanes,
438 -> 402 (double), 322 -> 294 (float), with the opcode census below
unchanged and byte-identical workload outputs. Opcode census over the
six ``$pureRec`` methods: ``ldc2_w``
93 -> 42, ``ldc_w`` 55 -> 50, ``ldc`` 11 -> 0, ``lconst_0`` 38 -> 63,
``lconst_1`` 11 -> 32, ``dconst_0``/``dconst_1`` 0/0 -> 2/3,
``fconst_0``/``fconst_1``/``fconst_2`` 0/0/0 -> 2/2/1, ``iconst_0`` 6
-> 11, ``iconst_1`` 6 -> 12. The 42 remaining ``ldc2_w`` are
non-canonical (quantum/tile/depth constants, masks, ``2L`` steps on
long lanes where no ``lconst_2`` exists, ``-0.0`` excluded from the
``$pureRec`` count) and the ``long 1.0-bits``/``1065353216`` pool
entries are bit-pattern cargo, not value ``1L``. The live driver keeps
every worker 100% inside ``$pureRec`` (one pushed frame) with
byte-identical outputs to the native GHC 9.14 oracle (the go
wrappers take the ``$direct`` bit-lane, where ``-0.0`` travels as
exact long-bits cargo ``0x8000...``), and every emitted classfile
passes ``ClassFile.verify`` plus ``Loader.check`` plus
``-Xverify:all``.

Scope note: ``-1L``, ``Long.MIN_VALUE``, sub-word masks (``0xffL``,
``0xffffL``, ``0xffffffffL``), fixed non-canonical constants
(``PURE_QUANTUM``, ``SIMD_TILE``, ``ABORT_COOLDOWN``, ``64``,
``16``, ``MAX_VALUE >>> shift``), ``String`` loads, and
``EmitterSupport`` magic-division internals stay ``ldc`` (pinned,
out of scope -- no single-byte form or no canonical value).

Positive (+): the helper shape pins (exact bit patterns, raw-bits
routing, identical ``ldc`` fallbacks), every literal call site routes
through the helpers, the opcode census above proves every canonical
literal load is now single-byte (``javap -c`` corroboration over the
same methods: zero canonical operands left under ``ldc``/``ldc2_w``),
the live driver below proves the recursive workers execute inside
``$pureRec`` (every run pushes exactly one frame) and compute exactly
the pre-fix values on general inputs across all six lanes, the
``-0.0`` probes print ``-0.0``/``-Infinity`` exactly (sign bit
preserved end to end through the ``$pure`` leaves),
the GHC 9.14 differential below proves byte-identical workload
outputs, no benchmark/symbol/workload-constant special-casing
exists in the touched regions, and every emitted classfile verifies
(``ClassFile.verify`` plus ``Loader.check`` plus ``-Xverify:all``
on every run).

Negative (-): an unknown primop refuses fail-closed at admission (no
partial class), truncated and non-class bytes measure refused instead
of a bogus zero, a missing method measures absent, the ``-0.0``
probes never print ``+0.0``/``Infinity``, and no new flags, system
properties, or environment reads exist in the touched regions (the
only ``getProperty`` literals are the pre-existing ``jvmDirect``
kill switches).

Regression: the pre-fix shape (bare ``m.cb.ldc(0.0)`` /
``m.cb.ldc(0L)`` / ``m.cb.ldc(0)`` literal loads, pre-fix
462/464/339 B workers with a 93/55/11 ``ldc2_w``/``ldc_w``/``ldc``
census) is gone -- this file fails on it (as it does on the
442/438/322 intermediate shape) -- while the non-literal
emission (masks, quantum/tile/fuel constants, ``-1L``/``MIN_VALUE``
loads, the slice-22 ``cmpBranch`` tails, the admission verdicts, and
the ``$pureRec`` linkage shape) stays intact.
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
PURE_SRC = COMP_SRC / "PureWorkerLowering.java"
DIRECT_SRC = COMP_SRC / "JvmDirectWorkerLowering.java"
SUPPORT_SRC = COMP_SRC / "EmitterSupport.java"

JAVA_HOME = Path(
    os.environ.get(
        "JAVA_HOME",
        next(
            iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))),
            Path(""),
        ).as_posix(),
    )
)

# Measured post-fix pins over the six $pureRec workers
# (pre-fix -> post-fix -> current): int lanes 462 -> 442 -> (406, 422,
# 422, 422), double 464 -> 438 -> 402, float 339 -> 322 -> 294. The
# later steps are W43 slice 26 (scalar-identity peephole) and the
# binder-slot aliasing/general guard hardening after it; the opcode
# census below is unchanged and the GHC differential oracles stayed
# byte-identical.
PURE_LENS_INT = (406, 422, 422, 422)
PURE_LEN_DOUBLE = 402
PURE_LEN_FLOAT = 294
CENSUS = {
    "pureRecMethods": 6,
    "dconst0": 2,
    "dconst1": 3,
    "fconst0": 2,
    "fconst1": 2,
    "fconst2": 1,
    "lconst0": 63,
    "lconst1": 32,
    "iconst0": 11,
    "iconst1": 12,
    "ldc": 0,
    "ldcw": 50,
    "ldc2w": 42,
}

INPUTS = (0, 1, 2, 5, 10)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _parse_code_lengths(class_bytes: bytes) -> dict[str, int]:
    """Map ``name+descriptor`` to ``CodeAttribute.code_length``.

    Minimal ``ClassFile`` reader (magic, constant pool, methods, ``Code``
    attributes only). MUTF-8 pool entries decode losslessly enough for
    ASCII method names (latin-1 is byte-preserving). Raises on
    malformed input (fail closed, never a bogus zero).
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
            utf8[i] = take(u2()).decode("latin-1")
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
    if (cand / "ghcjvm" / "compiler" / "Codegen.class").is_file():
        return cand
    return None


def _built_rts() -> Path | None:
    cand = REPO_ROOT / ".build" / "jvm" / "rts"
    if (cand / "ghcjvm" / "rts" / "Dispatcher.class").is_file():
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
    # Live GHC 9.14 oracle: the pinned Nix native-oracle package, never
    # a cold `nix develop` shell and never a PATH `ghc`.
    cands = sorted(Path("/nix/store").glob("*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _javap_section(classes_dir: Path, dotted: str, header_sub: str) -> str | None:
    """Disassemble one class, return the ``javap -c`` section for a method."""
    javap = _java_bin("javap")
    if javap is None:
        return None
    proc = subprocess.run(
        [str(javap), "-c", "-p", "-cp", str(classes_dir), dotted],
        capture_output=True,
        text=True,
        timeout=120,
    )
    if proc.returncode != 0:
        return None
    lines = proc.stdout.splitlines()
    for idx, line in enumerate(lines):
        if header_sub in line:
            body = []
            for follow in lines[idx:]:
                if follow == "" and body:
                    break
                body.append(follow)
            return "\n".join(body)
    return None


def _javap_full(classes_dir: Path, dotted: str) -> str | None:
    """Disassemble one class; return the whole ``javap -c`` output."""
    javap = _java_bin("javap")
    if javap is None:
        return None
    proc = subprocess.run(
        [str(javap), "-c", "-p", "-cp", str(classes_dir), dotted],
        capture_output=True,
        text=True,
        timeout=120,
    )
    if proc.returncode != 0:
        return None
    return proc.stdout


def _javap_purerec_bodies(full: str) -> str:
    """Concatenate the ``javap -c`` bodies of the ``$pureRec`` methods.

    Methods are blank-line separated; a method header is a two-space
    indented signature line. The first ``$pureRec(`` mention in a
    class is usually an invokevirtual comment inside a ``$pure``
    wrapper, so only chunks whose header line holds ``$pureRec(``
    count (fail closed: a missing header yields no body).
    """
    bodies = []
    for chunk in full.split("\n\n"):
        lines = chunk.splitlines()
        if lines and re.match(r"^  \S.*\$pureRec\(.*\);$", lines[0]):
            bodies.append(chunk)
    return "\n\n".join(bodies)


DRIVER_SRC = r"""// W43 slice 23 probe: compiles six recursive literal-loading
// workers (Int#/Word#/Float#/Double#/Int64#/Word64# lanes) plus -0.0
// sign-bit probes through the committed pipeline, verifies the class,
// checks the $pureRec opcode census internally, links each entry, and
// runs them over general inputs. Stdout is exactly the TALLY/CENSUS
// lines plus the workload lines (the GHC differential compares the
// workload lines byte-for-byte); refusal probes log to stderr. Any
// failure exits nonzero (fail closed, never a guessed value).
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.constantpool.ClassEntry;
import java.lang.constant.ClassDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class W43Slice23Driver {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    System.err.println((ok ? "ok slice23: " : "FAIL slice23: ") + name
        + (ok ? "" : " :: " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  static Lit wordLit(String value) {
    return new Lit("number", "word", value, null, null, null, null, null);
  }

  static Lit i64Lit(String value) {
    return new Lit("number", "int64", value, null, null, null, null, null);
  }

  static Lit w64Lit(String value) {
    return new Lit("number", "word64", value, null, null, null, null, null);
  }

  static Lit doubleLit(double v) {
    return new Lit("double", null, null,
        String.format("%016x", Double.doubleToRawLongBits(v)), null, null, null, null);
  }

  static Lit floatLit(float v) {
    return new Lit("float", null, null,
        String.format("%08x", Float.floatToRawIntBits(v) & 0xFFFF_FFFFL), null, null, null, null);
  }

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static final List<Rep> INT = List.of(Rep.INT);
  static final List<Rep> WORD = List.of(Rep.WORD);
  static final List<Rep> I64 = List.of(Rep.INT64);
  static final List<Rep> W64 = List.of(Rep.WORD64);
  static final List<Rep> DBL = List.of(Rep.DOUBLE);
  static final List<Rep> FLT = List.of(Rep.FLOAT);

  static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  static Expr laneCase(String op, Arg a, Arg b, List<Rep> lane, String into, Expr rhs) {
    return new CaseE(new OpE(primop(op), List.of(a, b), lane, null),
        localBinder(lid(into), lane), new AltType("prim", 0, null, lane.get(0)),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  // Recursive countdown worker over one lane:
  //   cmp n acc = if n == 0 then (acc + l0) + l1 else cmp (n - 1) step(acc)
  // where step(acc) = acc + s0 (+ s1 when stepTwo: the float worker).
  static Bind countdown(String module, String name, List<Rep> lane,
      String addOp, Lit l0, Lit l1, Lit s0, boolean stepTwo) {
    Ident f = gid("u", module, name);
    Ident n = lid("n" + name);
    Ident acc = lid("a" + name);
    Ident n1 = lid("n1" + name);
    Expr stepAcc = laneCase(addOp, new VarArg(acc), new LitArg(s0), lane, "t1" + name,
        stepTwo
            ? laneCase(addOp, new VarArg(lid("t1" + name)), new LitArg(l1), lane, "t2" + name,
                new App(f, List.of(new VarArg(n1), new VarArg(lid("t2" + name)))))
            : new App(f, List.of(new VarArg(n1), new VarArg(lid("t1" + name)))));
    // NOTE: the countdown decrement is always -# on INT n.
    Expr base = laneCase(addOp, new VarArg(acc), new LitArg(l0), lane, "b1" + name,
        laneCase(addOp, new VarArg(lid("b1" + name)), new LitArg(l1), lane, "b2" + name,
            new App(lid("b2" + name), List.of())));
    Expr done = new CaseE(new OpE(primop("-#"),
        List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), stepAcc)));
    Expr body = new CaseE(new OpE(primop("==#"),
        List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(lid("t" + name), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), base),
            new Alt("default", null, null, List.of(), done)));
    return fun(f, List.of(localBinder(n, INT), localBinder(acc, lane)), lane, body);
  }

  static List<Bind> workerBinds(String module) {
    List<Bind> binds = new ArrayList<>();
    binds.add(countdown(module, "cmpI", INT, "+#", intLit("0"), intLit("1"), intLit("2"), false));
    binds.add(countdown(module, "cmpW", WORD, "plusWord#",
        wordLit("0"), wordLit("1"), wordLit("2"), false));
    binds.add(countdown(module, "cmpI64", I64, "plusInt64#",
        i64Lit("0"), i64Lit("1"), i64Lit("2"), false));
    binds.add(countdown(module, "cmpW64", W64, "plusWord64#",
        w64Lit("0"), w64Lit("1"), w64Lit("2"), false));
    binds.add(countdown(module, "cmpD", DBL, "+##",
        doubleLit(0.0), doubleLit(1.0), doubleLit(1.0), false));
    binds.add(countdown(module, "cmpF", FLT, "plusFloat#",
        floatLit(0.0f), floatLit(1.0f), floatLit(2.0f), true));
    String[][] gos = {
      {"goI", "cmpI", "int"}, {"goW", "cmpW", "word"},
      {"goI64", "cmpI64", "int64"}, {"goW64", "cmpW64", "word64"},
      {"goD", "cmpD", "double"}, {"goF", "cmpF", "float"},
    };
    for (String[] g : gos) {
      Ident cmp = gid("u", module, g[1]);
      Ident gn = lid("g" + g[0]);
      Arg zero = switch (g[2]) {
        case "double" -> new LitArg(doubleLit(0.0));
        case "float" -> new LitArg(floatLit(0.0f));
        case "int64" -> new LitArg(i64Lit("0"));
        case "word64" -> new LitArg(w64Lit("0"));
        case "word" -> new LitArg(wordLit("0"));
        default -> new LitArg(intLit("0"));
      };
      List<Rep> res = switch (g[2]) {
        case "double" -> DBL;
        case "float" -> FLT;
        case "int64" -> I64;
        case "word64" -> W64;
        case "word" -> WORD;
        default -> INT;
      };
      Expr goBody = new CaseE(new App(cmp, List.of(new VarArg(gn), zero)),
          localBinder(lid("gr" + g[0]), res),
          new AltType("prim", 0, null, res.get(0)),
          List.of(new Alt("default", null, null, List.of(), new App(lid("gr" + g[0]), List.of()))));
      binds.add(fun(gid("u", module, g[0]), List.of(localBinder(gn, INT)), res, goBody));
    }
    // -0.0 sign-bit probes: zD x = x == 0.0 ? -0.0 : x (LitE return path);
    // qD x = 1.0 / x (LitArg operand path); go wrappers pass -0.0.
    {
      Ident x = lid("zx");
      Expr body = new CaseE(new OpE(primop("==##"),
          List.of(new VarArg(x), new LitArg(doubleLit(0.0))), INT, null),
          localBinder(lid("zw"), INT), new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("1"), List.of(), new LitE(doubleLit(-0.0))),
              new Alt("default", null, null, List.of(), new App(x, List.of()))));
      binds.add(fun(gid("u", module, "negZD"), List.of(localBinder(x, DBL)), DBL, body));
      Expr qbody = new CaseE(new OpE(primop("/##"),
          List.of(new LitArg(doubleLit(1.0)), new VarArg(x)), DBL, null),
          localBinder(lid("zq"), DBL), new AltType("prim", 0, null, Rep.DOUBLE),
          List.of(new Alt("default", null, null, List.of(), new App(lid("zq"), List.of()))));
      binds.add(fun(gid("u", module, "divNegZD"), List.of(localBinder(x, DBL)), DBL, qbody));
      Expr goz = new CaseE(
          new App(gid("u", module, "negZD"), List.of(new LitArg(doubleLit(-0.0)))),
          localBinder(lid("gzr"), DBL), new AltType("prim", 0, null, Rep.DOUBLE),
          List.of(new Alt("default", null, null, List.of(), new App(lid("gzr"), List.of()))));
      binds.add(fun(gid("u", module, "goZD"), List.of(localBinder(lid("gzn"), INT)), DBL, goz));
      Expr goq = new CaseE(
          new App(gid("u", module, "divNegZD"), List.of(new LitArg(doubleLit(-0.0)))),
          localBinder(lid("gqr"), DBL), new AltType("prim", 0, null, Rep.DOUBLE),
          List.of(new Alt("default", null, null, List.of(), new App(lid("gqr"), List.of()))));
      binds.add(fun(gid("u", module, "goQD"), List.of(localBinder(lid("gqn"), INT)), DBL, goq));
    }
    {
      Ident x = lid("zfx");
      Expr body = new CaseE(new OpE(primop("eqFloat#"),
          List.of(new VarArg(x), new LitArg(floatLit(0.0f))), INT, null),
          localBinder(lid("zfw"), INT), new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("1"), List.of(), new LitE(floatLit(-0.0f))),
              new Alt("default", null, null, List.of(), new App(x, List.of()))));
      binds.add(fun(gid("u", module, "negZF"), List.of(localBinder(x, FLT)), FLT, body));
      Expr qbody = new CaseE(new OpE(primop("divideFloat#"),
          List.of(new LitArg(floatLit(1.0f)), new VarArg(x)), FLT, null),
          localBinder(lid("zfq"), FLT), new AltType("prim", 0, null, Rep.FLOAT),
          List.of(new Alt("default", null, null, List.of(), new App(lid("zfq"), List.of()))));
      binds.add(fun(gid("u", module, "divNegZF"), List.of(localBinder(x, FLT)), FLT, qbody));
      Expr goz = new CaseE(
          new App(gid("u", module, "negZF"), List.of(new LitArg(floatLit(-0.0f)))),
          localBinder(lid("gzfr"), FLT), new AltType("prim", 0, null, Rep.FLOAT),
          List.of(new Alt("default", null, null, List.of(), new App(lid("gzfr"), List.of()))));
      binds.add(fun(gid("u", module, "goZF"), List.of(localBinder(lid("gzfn"), INT)), FLT, goz));
      Expr goq = new CaseE(
          new App(gid("u", module, "divNegZF"), List.of(new LitArg(floatLit(-0.0f)))),
          localBinder(lid("gqfr"), FLT), new AltType("prim", 0, null, Rep.FLOAT),
          List.of(new Alt("default", null, null, List.of(), new App(lid("gqfr"), List.of()))));
      binds.add(fun(gid("u", module, "goQF"), List.of(localBinder(lid("gqfn"), INT)), FLT, goq));
    }
    return binds;
  }

  static Doc workerDoc(String module) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(true, workerBinds(module))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  static Codegen compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    return new Codegen(admission, doc, verdicts);
  }

  static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return 0;
  }

  static String showResult(String rep, Fiber f) {
    return switch (rep) {
      case "double" -> Double.toString(Double.longBitsToDouble(f.w[0]));
      case "float" -> Float.toString(Float.intBitsToFloat((int) f.w[0]));
      default -> Long.toString(f.w[0]);
    };
  }

  public static void main(String[] args) throws Exception {
    Path work = Path.of(args[0]);
    Files.createDirectories(work);
    String module = "W43Slice23Worker";
    Codegen cg = compileDoc(workerDoc(module));
    byte[] bytes = cg.compile();
    String dotted = cg.className.replace('/', '.');
    Path out = work.resolve(cg.className + ".class");
    Files.createDirectories(out.getParent());
    Files.write(out, bytes);
    check("worker module compiles", true, "");

    int recs = 0;
    int directs = 0;
    int dconst0 = 0;
    int dconst1 = 0;
    int fconst0 = 0;
    int fconst1 = 0;
    int fconst2 = 0;
    int lconst0 = 0;
    int lconst1 = 0;
    int iconst0 = 0;
    int iconst1 = 0;
    int ldc = 0;
    int ldcw = 0;
    int ldc2w = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String nm = m.methodName().stringValue();
      if (nm.contains("$pureRec")) {
        recs++;
        if (!m.code().isEmpty()) {
          for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
            if (el instanceof Instruction ins) {
              switch (ins.opcode()) {
                case DCONST_0 -> dconst0++;
                case DCONST_1 -> dconst1++;
                case FCONST_0 -> fconst0++;
                case FCONST_1 -> fconst1++;
                case FCONST_2 -> fconst2++;
                case LCONST_0 -> lconst0++;
                case LCONST_1 -> lconst1++;
                case ICONST_0 -> iconst0++;
                case ICONST_1 -> iconst1++;
                case LDC -> ldc++;
                case LDC_W -> ldcw++;
                case LDC2_W -> ldc2w++;
                default -> {
                }
              }
            }
          }
        }
      }
      if (nm.contains("$jvmDirect")) {
        directs++;
      }
    }
    check("exactly six $pureRec workers", recs == 6, "n=" + recs);
    check("no $jvmDirect worker here", directs == 0, "n=" + directs);
    System.out.println("TALLY pureRecMethods=" + recs + " jvmDirectMethods=" + directs
        + " dconst0=" + dconst0 + " dconst1=" + dconst1
        + " fconst0=" + fconst0 + " fconst1=" + fconst1 + " fconst2=" + fconst2
        + " lconst0=" + lconst0 + " lconst1=" + lconst1
        + " iconst0=" + iconst0 + " iconst1=" + iconst1
        + " ldc=" + ldc + " ldcw=" + ldcw + " ldc2w=" + ldc2w
        + " class=" + dotted);

    try {
      ClassModel model = ClassFile.of().parse(bytes);
      ClassEntry superEntry = model.superclass().orElse(null);
      ClassDesc self = model.thisClass().asSymbol();
      ClassHierarchyResolver resolver =
          ClassHierarchyResolver.of(List.of(), Map.of(self, superEntry.asSymbol()))
              .orElse(ClassHierarchyResolver.defaultResolver());
      var errors =
          ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(resolver)).verify(model);
      check("classfile verifies with 0 errors", errors.isEmpty(), String.valueOf(errors));
    } catch (Exception e) {
      check("classfile verifies with 0 errors", false, String.valueOf(e));
    }
    try {
      Loader.check(cg.className, cg.className, bytes);
      check("loader admits worker class", true, "");
    } catch (Loader.Rejected e) {
      check("loader admits worker class", false, String.valueOf(e));
    }

    Info entry;
    try {
      Map<String, byte[]> files = new LinkedHashMap<>();
      files.put(cg.className + ".class", bytes);
      Admission admission = new Admission(Map.of(module, workerDoc(module)));
      Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
      Doc doc = workerDoc(module);
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            Admission.Verdict v = admission.admitBind(doc, b);
            verdicts.put(v.id().key(), v);
          }
        }
      }
      files.put(cg.className + ".link.json",
          cg.manifest(new ArrayList<>(verdicts.values()))
              .getBytes(StandardCharsets.UTF_8));
      entry = new Linker(files).link(module, "goI", 1, List.of("int"), List.of("int"));
      check("entry links", entry != null, "null");
    } catch (Exception e) {
      check("entry links", false, String.valueOf(e));
      System.exit(1);
      return;
    }
    // Runs: {label, entry, argRep, resultRep, argWord, inputToken}.
    // Lane workers run through their go wrappers (entry bridge ->
    // $direct -> $pureRec, one pushed frame). The -0.0 probes link
    // the $pure leaves directly with lane-typed -0.0 arguments, so
    // the LitE-return and LitArg-operand paths of the canonical
    // loaders execute (the go wrappers take the $direct bit-lane).
    String[][] runs = {
      {"goI", "goI", "int", "int", "0", "INPUT"},
      {"goW", "goW", "int", "word", "0", "INPUT"},
      {"goI64", "goI64", "int", "int64", "0", "INPUT"},
      {"goW64", "goW64", "int", "word64", "0", "INPUT"},
      {"goD", "goD", "int", "double", "0", "INPUT"},
      {"goF", "goF", "int", "float", "0", "INPUT"},
      {"goZD", "negZD", "double", "double",
          String.valueOf(0x8000000000000000L), "-0.0"},
      {"goQD", "divNegZD", "double", "double",
          String.valueOf(0x8000000000000000L), "-0.0"},
      {"goZF", "negZF", "float", "float",
          String.valueOf(0x80000000L), "-0.0f"},
      {"goQF", "divNegZF", "float", "float",
          String.valueOf(0x80000000L), "-0.0f"},
    };
    long[] inputs = {0L, 1L, 2L, 5L, 10L};
    for (String[] r : runs) {
      Info runEntry;
      try {
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.put(cg.className + ".class", bytes);
        Admission admission = new Admission(Map.of(module, workerDoc(module)));
        Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
        Doc doc = workerDoc(module);
        for (Item item : doc.bindings()) {
          if (item instanceof BindGroup g) {
            for (Bind b : g.binds()) {
              Admission.Verdict v = admission.admitBind(doc, b);
              verdicts.put(v.id().key(), v);
            }
          }
        }
        files.put(cg.className + ".link.json",
            cg.manifest(new ArrayList<>(verdicts.values()))
                .getBytes(StandardCharsets.UTF_8));
        runEntry = new Linker(files).link(module, r[1], 1, List.of(r[2]), List.of(r[3]));
      } catch (Exception e) {
        check("entry links " + r[0], false, String.valueOf(e));
        System.exit(1);
        return;
      }
      if ("INPUT".equals(r[5])) {
        for (long in : inputs) {
          Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
          if (!f.reserve(4, 8)) {
            throw new IllegalStateException("reserve: " + f.faultMessage());
          }
          f.pushInfo(Stop.frame(1, 0));
          f.w[0] = in;
          f.next = runEntry;
          runToDone(f);
          if (f.framesPushed != 1) {
            check("one pushed frame " + r[0] + " n=" + in, false, "frames=" + f.framesPushed);
            System.exit(1);
          }
          System.out.println("w " + r[0] + " " + in + " = " + showResult(r[3], f));
        }
      } else {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        if (!f.reserve(4, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushInfo(Stop.frame(1, 0));
        f.w[0] = Long.parseLong(r[4]);
        f.next = runEntry;
        runToDone(f);
        if (f.framesPushed != 1) {
          check("one pushed frame " + r[0], false, "frames=" + f.framesPushed);
          System.exit(1);
        }
        System.out.println("w " + r[0] + " " + r[5] + " = " + showResult(r[3], f));
      }
    }
    check("every run pushes exactly one frame", true, "");

    // Negative: an unknown primop refuses at admission
    // (fail closed, never a partial class).
    try {
      List<Bind> bogus = new ArrayList<>();
      bogus.add(countdown("W43Slice23Bogus", "bogus", INT, "==bogus#",
          intLit("0"), intLit("1"), intLit("2"), false));
      compileDoc(new Doc("u", "W43Slice23Bogus", List.of(), List.of(new BindGroup(true, bogus)),
          Map.of(), Map.of(), Map.of(),
          new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of())));
      System.err.println("REFUSAL_MISSING bad-primop");
      System.exit(1);
    } catch (Exception e) {
      System.err.println("REFUSAL_OK bad-primop " + e.getClass().getSimpleName());
    }
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
    System.err.println("ok driver done");
  }
}
"""

GHC_SRC = r"""import Data.Int (Int64)
import Data.Word (Word64)
cmpI :: Int -> Int -> Int
cmpI n acc = if n == 0 then (acc + 0) + 1 else cmpI (n - 1) (acc + 2)
cmpW :: Int -> Word -> Word
cmpW n acc = if n == 0 then (acc + 0) + 1 else cmpW (n - 1) (acc + 2)
cmpI64 :: Int -> Int64 -> Int64
cmpI64 n acc = if n == 0 then (acc + 0) + 1 else cmpI64 (n - 1) (acc + 2)
cmpW64 :: Int -> Word64 -> Word64
cmpW64 n acc = if n == 0 then (acc + 0) + 1 else cmpW64 (n - 1) (acc + 2)
cmpD :: Int -> Double -> Double
cmpD n acc = if n == 0 then (acc + 0.0) + 1.0 else cmpD (n - 1) (acc + 1.0)
cmpF :: Int -> Float -> Float
cmpF n acc = if n == 0 then (acc + 0.0) + 1.0 else cmpF (n - 1) ((acc + 2.0) + 1.0)
negD :: Double -> Double
negD x = if x == 0.0 then -0.0 else x
negF :: Float -> Float
negF x = if x == 0.0 then -0.0 else x
main :: IO ()
main = do
  mapM_ (\n -> putStrLn ("w goI " ++ show n ++ " = " ++ show (cmpI n 0))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goW " ++ show n ++ " = " ++ show (cmpW n 0))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goI64 " ++ show n ++ " = " ++ show (cmpI64 n 0))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goW64 " ++ show n ++ " = " ++ show (cmpW64 n 0))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goD " ++ show n ++ " = " ++ show (cmpD n 0.0))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goF " ++ show n ++ " = " ++ show (cmpF n 0.0))) [0, 1, 2, 5, 10 :: Int]
  putStrLn ("w goZD -0.0 = " ++ show (negD (-0.0)))
  putStrLn ("w goQD -0.0 = " ++ show (1.0 / (-0.0) :: Double))
  putStrLn ("w goZF -0.0f = " ++ show (negF (-0.0)))
  putStrLn ("w goQF -0.0f = " ++ show (1.0 / (-0.0) :: Float))
"""


def _build_driver(work: Path, compiler: Path, rts: Path) -> tuple[Path, Path]:
    """Compile the embedded driver; return (classes_dir, emit_dir)."""
    javac = _java_bin("javac")
    if javac is None:
        raise unittest.SkipTest("needs a JDK (javac)")
    src = work / "W43Slice23Driver.java"
    src.write_text(DRIVER_SRC, encoding="utf-8")
    classes = work / "driver-classes"
    classes.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [str(javac), "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(compiler) + os.pathsep + str(rts),
         "-d", str(classes), str(src)],
        capture_output=True,
        text=True,
        timeout=300,
    )
    if proc.returncode != 0:
        raise AssertionError(f"driver javac failed:\n{proc.stderr}")
    return (classes, work / "emitted")


def _run_driver(classes: Path, emit_dir: Path, compiler: Path,
               rts: Path) -> subprocess.CompletedProcess[str]:
    java = _java_bin("java")
    if java is None:
        raise unittest.SkipTest("needs a JDK (java)")
    emit_dir.mkdir(parents=True, exist_ok=True)
    cmd = [str(java), "-Xverify:all", "-Xss64m",
           "-cp", str(classes) + os.pathsep + str(compiler)
           + os.pathsep + str(rts),
           "ghcjvm.compiler.W43Slice23Driver", str(emit_dir)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class Slice23StaticShape(unittest.TestCase):
    """Positive (+): the helper shape exists with its pins."""

    BANNED_NAMES = (
        "nofib", "NoFib", "benchmark", "Benchmark",
        "word-bitops", "divmod", "bernoulli", "sieve",
        "fusion", "s0-managed",
    )

    def test_push_double_matches_plus_zero_and_one_bits(self) -> None:
        # Regression core, FP sign-bit discipline: only the exact
        # +0.0/+1.0 raw patterns take dconst; -0.0 (0x8...) and every
        # other double keep the bit-exact ldc. Fails pre-fix (no
        # pushDoubleBits; bare m.cb.ldc(0.0) in returnDummy).
        text = _read(SUPPORT_SRC)
        self.assertIn("public static void pushDoubleBits(CodeBuilder cb, long bits)", text)
        self.assertIn("if (bits == 0x0000000000000000L) {", text)
        self.assertIn("if (bits == 0x3FF0000000000000L) {", text)
        self.assertIn("cb.ldc(Double.longBitsToDouble(bits));", text)
        self.assertIn("Double.doubleToRawLongBits(v)", text)
        self.assertNotIn("== 0.0", text)

    def test_push_float_matches_plus_zero_one_two_bits(self) -> None:
        text = _read(SUPPORT_SRC)
        self.assertIn("public static void pushFloatBits(CodeBuilder cb, int bits)", text)
        self.assertIn("if (bits == 0x00000000) {", text)
        self.assertIn("if (bits == 0x3F800000) {", text)
        self.assertIn("if (bits == 0x40000000) {", text)
        self.assertIn("cb.fconst_2();", text)
        self.assertIn("cb.ldc(Float.intBitsToFloat(bits));", text)
        self.assertIn("Float.floatToRawIntBits(v)", text)

    def test_push_long_and_push_int_cover_canonical_sets(self) -> None:
        text = _read(SUPPORT_SRC)
        self.assertIn("public static void pushLong(CodeBuilder cb, long v)", text)
        self.assertIn("public static void pushInt(CodeBuilder cb, int v)", text)
        for line in ("cb.lconst_0();", "cb.lconst_1();", "cb.ldc(v);"):
            self.assertIn(line, text)
        for line in ("cb.iconst_m1();", "cb.iconst_0();", "cb.iconst_5();",
                     "cb.bipush(v);", "cb.sipush(v);", "cb.ldc(v);"):
            self.assertIn(line, text)

    def test_unsigned_to_floating_uses_fconst_2(self) -> None:
        # The one in-scope EmitterSupport literal site: 2.0f takes the
        # single-byte fconst_2; 2.0d keeps its ldc (no dconst_2).
        text = _read(SUPPORT_SRC)
        self.assertNotIn("cb.ldc(2.0f);", text)
        self.assertIn("cb.ldc(2.0d);", text)

    def test_no_bare_canonical_ldc_in_lowerings(self) -> None:
        # Regression core: no literal site emits a canonical value via
        # ldc anymore -- every 0.0/1.0, 0.0f/1.0f/2.0f, 0L/1L, and
        # -1..5 load routes through the helpers. Fails pre-fix on all
        # three files (bare m.cb.ldc(0.0)/ldc(0L)/ldc(0)/...).
        for path in (PURE_SRC, DIRECT_SRC):
            with self.subTest(path=path.name):
                text = _read(path)
                self.assertEqual(
                    re.findall(r"\bldc\((0\.0|1\.0|0\.0f|1\.0f|2\.0f|0L|1L|[0-2])\)", text), [])
                self.assertEqual(
                    re.findall(r"cb\.ldc\((Double\.longBitsToDouble|Float\.intBitsToFloat|litWord)", text),
                    [])

    def test_literal_sites_route_through_helpers(self) -> None:
        # Every rerouted family is present with its helper on both
        # lowering paths (representative pins; the census below proves
        # the emission end to end).
        pure = _read(PURE_SRC)
        direct = _read(DIRECT_SRC)
        for text in (pure, direct):
            self.assertIn("EmitterSupport.pushLong(m.cb, litWord(", text)
        self.assertIn("EmitterSupport.pushDoubleBits(m.cb, litWord(lit));", pure)
        self.assertIn("EmitterSupport.pushFloatBits(m.cb, (int) litWord(lit));", pure)
        self.assertIn("EmitterSupport.pushDouble(m.cb, 0.0);", pure)
        self.assertIn("EmitterSupport.pushFloat(m.cb, 0.0f);", pure)
        self.assertIn("EmitterSupport.pushLong(m.cb, (long) ticks);", pure)
        self.assertIn("EmitterSupport.pushLong(m.cb, plan.limitLit());", pure)
        self.assertIn("EmitterSupport.pushInt(m.cb, ctx.conTag(a.con().key()));", pure)
        self.assertIn("EmitterSupport.pushInt(m.cb, ctx.conTag(a.con().key()));", direct)
        self.assertIn("EmitterSupport.pushLong(m.cb, (long) cons.size());", direct)

    def test_emit_paths_dispatch_no_immediates(self) -> None:
        # INV-QUAL-006: the helpers canonicalize purely by value -- no
        # immediate, benchmark, symbol, lane, or workload constant
        # participates, and every fallback is exactly the old ldc.
        text = _read(SUPPORT_SRC)
        helpers = text[text.index("W43 slice 23 canonical loads"):]
        self.assertEqual(re.findall(r"\.imm\(\)", helpers), [])
        for token in self.BANNED_NAMES:
            with self.subTest(token=token):
                self.assertNotIn(token, helpers, token)
        for path in (PURE_SRC, DIRECT_SRC):
            with self.subTest(path=path.name):
                body = _read(path)
                self.assertNotIn("EmitterSupport.pushInt(m.cb, benchmark", body)
                for token in self.BANNED_NAMES:
                    with self.subTest(token=token):
                        self.assertNotIn("pushInt(m.cb, " + token, body)
                        self.assertNotIn("pushLong(m.cb, " + token, body)

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the only getProperty literals in either
        # file are the pre-existing jvmDirect debug/trace switches;
        # no getenv, no new -Dghcjvm reads in the touched regions.
        lits = set(re.findall(r"getProperty\(\"([^\"]+)\"\)",
                              _read(DIRECT_SRC) + _read(PURE_SRC)))
        self.assertEqual(lits, {"jvmDirect.debug", "jvmDirect.trace"})
        self.assertIn('"ghcjvm.codegen.jvmDirect"', _read(DIRECT_SRC))
        self.assertNotIn("getenv", _read(DIRECT_SRC))
        self.assertNotIn("getenv", _read(PURE_SRC))
        helpers = _read(SUPPORT_SRC)[_read(SUPPORT_SRC).index("W43 slice 23 canonical loads"):]
        self.assertNotIn("getProperty", helpers)
        self.assertNotIn("getenv", helpers)

    def test_neighbor_pins_hold(self) -> None:
        # Pinned out-of-scope boundary: no single-byte form exists for
        # these, or the value is a fixed non-canonical constant, so
        # they stay ldc by design (and stay bit-identical).
        pure = _read(PURE_SRC)
        self.assertIn("m.cb.ldc(-1L);", pure)
        self.assertIn("m.cb.ldc(Long.MIN_VALUE);", pure)
        self.assertIn("m.cb.ldc(PURE_QUANTUM);", pure)
        self.assertIn("m.cb.ldc(SIMD_TILE);", pure)
        self.assertIn("m.cb.ldc(0xFFFF);", pure)
        direct = _read(DIRECT_SRC)
        self.assertIn("m.cb.ldc(-1L);", direct)
        self.assertIn("m.cb.ldc(0xffL);", direct)
        self.assertIn("m.cb.ldc(0xFFFF_FFFFL);", direct)
        self.assertIn("m.cb.ldc(JvmDirectSupport.ABORT_COOLDOWN);", direct)
        self.assertIn("m.cb.ldc(512L);", direct)
        self.assertIn("m.cb.ldc((long) JvmDirectSupport.JVM_DIRECT_QUANTUM);", direct)
        self.assertIn("cb.ldc((1L << bits) - 1);", _read(SUPPORT_SRC))


class Slice23DriverMixin:
    """Builds the driver once per class; skips without a toolchain."""

    driver_classes: Path | None = None
    driver_emit: Path | None = None
    driver_proc: subprocess.CompletedProcess[str] | None = None
    driver_tally: dict[str, str] = {}
    driver_class: str | None = None

    @classmethod
    def _ensure_driver(cls) -> None:
        if cls.driver_proc is not None:
            return
        compiler = _built_compiler()
        rts = _built_rts()
        if compiler is None or rts is None:
            raise unittest.SkipTest(
                "needs built compiler+rts classes "
                "(.build/jvm/compiler, .build/jvm/rts)"
            )
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice23-"))
        cls.driver_classes, cls.driver_emit = _build_driver(work, compiler, rts)
        assert cls.driver_classes is not None and cls.driver_emit is not None
        proc = _run_driver(cls.driver_classes, cls.driver_emit, compiler, rts)
        if proc.returncode != 0:
            raise AssertionError(
                f"driver failed rc={proc.returncode}\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}"
            )
        if "REFUSAL_OK bad-primop" not in proc.stderr:
            raise AssertionError(
                "driver never refused the bogus primop:\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}"
            )
        tally = {}
        for line in proc.stdout.splitlines():
            if line.startswith("TALLY "):
                for field in line[len("TALLY "):].split():
                    key, _, value = field.partition("=")
                    tally[key] = value
        for key in ("pureRecMethods", "jvmDirectMethods", "dconst0",
                    "dconst1", "fconst0", "fconst1", "fconst2",
                    "lconst0", "lconst1", "iconst0", "iconst1",
                    "ldc", "ldcw", "ldc2w", "class"):
            if key not in tally:
                raise AssertionError(
                    f"driver TALLY missing {key}:\nstdout={proc.stdout}"
                )
        cls.driver_tally = tally
        cls.driver_class = tally["class"]
        cls.driver_proc = proc

    def _workload_lines(self) -> list[str]:
        assert type(self).driver_proc is not None
        return [line for line in type(self).driver_proc.stdout.splitlines()
                if line.startswith("w ")]

    def _emitted_bytes(self) -> bytes:
        assert type(self).driver_emit is not None
        assert type(self).driver_class is not None
        path = type(self).driver_emit / (
            type(self).driver_class.replace(".", "/") + ".class")
        if not path.is_file():
            raise AssertionError(f"driver emitted no {path}")
        return path.read_bytes()


class Slice23BytecodeMetrics(Slice23DriverMixin, unittest.TestCase):
    """Positive (+): every canonical literal load is single-byte."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_purerec_code_lengths(self) -> None:
        # Int lanes 462 -> 442 -> (406, 422, 422, 422), double
        # 464 -> 438 -> 402, float 339 -> 322 -> 294 (later steps:
        # slice 26 plus binder-slot aliasing). Fails pre-fix
        # (462/464/339) and on the 442/438/322 intermediate shape.
        table = _parse_code_lengths(self._emitted_bytes())
        got = sorted(v for k, v in table.items() if "$pureRec" in k)
        self.assertEqual(len(got), 6, f"want 6 $pureRec methods: {sorted(table)}")
        self.assertEqual(got, [294, 402, 406, 422, 422, 422],
                         f"$pureRec lengths={got}")
        for key, value in table.items():
            if "$pureRec" not in key:
                continue
            if key.endswith(")D"):
                self.assertEqual(value, PURE_LEN_DOUBLE, key)
            elif key.endswith(")F"):
                self.assertEqual(value, PURE_LEN_FLOAT, key)
            else:
                self.assertIn(value, PURE_LENS_INT, key)

    def test_opcode_census(self) -> None:
        # Pre-fix -> post-fix: ldc2w 93 -> 42, ldcw 55 -> 50, ldc 11
        # -> 0, lconst0 38 -> 63, lconst1 11 -> 32, dconst 0/0 -> 2/3,
        # fconst 0/0/0 -> 2/2/1, iconst0 6 -> 11, iconst1 6 -> 12.
        # Fails pre-fix on the ldc and the zero const counts.
        tally = type(self).driver_tally
        self.assertEqual(tally["pureRecMethods"], "6")
        self.assertEqual(tally["jvmDirectMethods"], "0")
        for key, want in CENSUS.items():
            if key in ("pureRecMethods",):
                continue
            with self.subTest(op=key):
                self.assertEqual(int(tally[key]), want,
                                 f"{key}={tally[key]} want {want}")

    def test_javap_purerec_no_canonical_ldc(self) -> None:
        # Independent corroboration of the in-driver ClassFile-API
        # census: javap -c over the same class shows zero canonical
        # operands under ldc/ldc2_w in $pureRec methods, and the exact
        # pinned single-byte counts from the TALLY.
        assert type(self).driver_emit is not None
        assert type(self).driver_class is not None
        full = _javap_full(type(self).driver_emit, type(self).driver_class)
        if full is None:
            self.skipTest("needs a JDK (javap) plus emitted classes")
        assert full is not None
        section = _javap_purerec_bodies(full)
        self.assertIn("$pureRec(", section)
        self.assertEqual(section.count("dconst_0"), CENSUS["dconst0"])
        self.assertEqual(section.count("dconst_1"), CENSUS["dconst1"])
        self.assertEqual(section.count("fconst_0"), CENSUS["fconst0"])
        self.assertEqual(section.count("fconst_1"), CENSUS["fconst1"])
        self.assertEqual(section.count("fconst_2"), CENSUS["fconst2"])
        self.assertEqual(section.count("lconst_0"), CENSUS["lconst0"])
        self.assertEqual(section.count("lconst_1"), CENSUS["lconst1"])
        ldc_operands = re.findall(
            r"ldc2?_w?\s+#\d+\s+//\s+(long|double|float|int)\s+(\S+)", section)
        for kind, value in ldc_operands:
            with self.subTest(ldc=f"{kind} {value}"):
                if kind == "long":
                    self.assertNotIn(value, ("0l", "1l"))
                elif kind == "double":
                    self.assertNotIn(value, ("0.0d", "1.0d"))
                elif kind == "float":
                    self.assertNotIn(value, ("0.0f", "1.0f", "2.0f"))
                elif kind == "int":
                    self.assertNotIn(int(value),
                                    (-1, 0, 1, 2, 3, 4, 5))
        # The only native -0.0 pool loads are the two sign-bit
        # probes in $pure leaves (the LitE returns); no $pureRec
        # method const-folds -0.0 to +0.0. The go wrappers take the
        # $direct bit-lane, where -0.0 travels as exact long-bits
        # cargo (0x8000...), verified live by the -0.0/-Infinity
        # workload lines instead.
        self.assertEqual(len(re.findall(r"// double -0\.0d", full)), 1)
        self.assertEqual(len(re.findall(r"// float -0\.0f", full)), 1)
        self.assertIn("// long -9223372036854775808l", full)

    def test_worker_linkage_shapes_hold(self) -> None:
        # The $pureRec linkage shapes are unchanged: int lanes return
        # raw long, double/float return native, all with the same
        # (Fiber, n, acc, depth, abort) parameters.
        table = _parse_code_lengths(self._emitted_bytes())
        int_methods = [k for k in table if "$pureRec" in k and k.endswith(")J")]
        dbl_methods = [k for k in table if "$pureRec" in k and k.endswith(")D")]
        flt_methods = [k for k in table if "$pureRec" in k and k.endswith(")F")]
        self.assertEqual(len(int_methods), 4, f"int lanes: {sorted(table)}")
        self.assertEqual(len(dbl_methods), 1, f"double lane: {sorted(table)}")
        self.assertEqual(len(flt_methods), 1, f"float lane: {sorted(table)}")

    def test_exact_small_values_live(self) -> None:
        # All six lanes run over INPUTS plus the four sign probes; the
        # exact values are pinned by the GHC differential below.
        lines = self._workload_lines()
        self.assertEqual(len(lines), 6 * len(INPUTS) + 4,
                         f"want {6 * len(INPUTS) + 4} workload lines, got {len(lines)}")
        for line in lines:
            self.assertRegex(
                line, r"^w \S+ \S+ = -?(Infinity|\d+(\.\d+)?)$",
                f"malformed workload line {line!r}")


class Slice23WorkloadOracle(Slice23DriverMixin, unittest.TestCase):
    """Positive (+): the workers match native GHC 9.14 exactly."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _ghc_stdout(self) -> str:
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest("needs the native GHC 9.14 oracle "
                          "(*-ghc-jvm-native-oracle-9.14/bin/ghc)")
        assert ghc is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice23-ghc-"))
        src = work / "Oracle.hs"
        binary = work / "oracle"
        src.write_text(GHC_SRC, encoding="utf-8")
        proc = subprocess.run(
            [str(ghc), "-O2", "-o", str(binary), str(src)],
            capture_output=True,
            text=True,
            timeout=300,
        )
        if proc.returncode != 0:
            raise AssertionError(f"GHC oracle build failed:\n{proc.stderr}")
        proc = subprocess.run(
            [str(binary)], capture_output=True, text=True, timeout=120)
        if proc.returncode != 0:
            raise AssertionError(
                f"GHC oracle failed rc={proc.returncode}\n{proc.stderr}"
            )
        return proc.stdout

    def test_workload_stdout_identical(self) -> None:
        jvm_out = "\n".join(self._workload_lines()) + "\n"
        ghc_out = self._ghc_stdout()
        self.assertEqual(jvm_out, ghc_out,
                         f"JVM worker diverges from GHC 9.14 oracle:\n"
                         f"jvm={jvm_out!r}\nghc={ghc_out!r}")

    def test_negzero_sign_bit_live(self) -> None:
        # The sign bit survives end to end: the probes print -0.0
        # (not +0.0) and the quotients print -Infinity (not
        # +Infinity). A -0.0 -> dconst_0/fconst_0 miscompilation
        # would print +0.0/+Infinity here.
        lines = self._workload_lines()
        by_entry = {line.split()[1]: line.split("= ")[1] for line in lines}
        self.assertEqual(by_entry["goZD"], "-0.0")
        self.assertEqual(by_entry["goQD"], "-Infinity")
        self.assertEqual(by_entry["goZF"], "-0.0")
        self.assertEqual(by_entry["goQF"], "-Infinity")


class Slice23Negative(Slice23DriverMixin, unittest.TestCase):
    """Negative (-): refusals stay fail-closed, metrics never guess."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_bad_primop_refused(self) -> None:
        # The bogus comparison is refused at admission (stderr
        # REFUSAL_OK); the driver exits nonzero if it is not.
        assert type(self).driver_proc is not None
        self.assertIn("REFUSAL_OK bad-primop",
                      type(self).driver_proc.stderr)
        self.assertNotIn("REFUSAL_MISSING",
                         type(self).driver_proc.stderr)

    def test_truncated_bytes_refused(self) -> None:
        raw = self._emitted_bytes()
        with self.assertRaises(ValueError):
            _parse_code_lengths(raw[: len(raw) // 2])

    def test_non_class_bytes_refused(self) -> None:
        with self.assertRaises(ValueError):
            _parse_code_lengths(b"\x00" * 64)

    def test_missing_method_absent(self) -> None:
        table = _parse_code_lengths(self._emitted_bytes())
        self.assertNotIn("noSuchMethod(J)J", table)

