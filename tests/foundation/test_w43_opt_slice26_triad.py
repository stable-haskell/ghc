# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 26 (scalar-identity peephole).

Diagnosis (Wave 43 general compiler optimization, INV-QUAL-006): every
long-lane ``BINARY``/``SHIFT`` site in ``PureWorkerLowering`` and
``JvmDirectWorkerLowering`` loads both operands and emits the JVM op
unconditionally, even when a literal operand is the operation's identity
(``x - 0``, ``x * 1``, ``x & -1``, ``x | 0``, ``x ^ 0``, ``x << 0`` and
the lane/64-bit spellings). The identity push plus the op are dead
density on every program: the identities hold mod 2^64 on the shared
JVM-long carrier of all four lanes, and a shift by literal ``0`` is the
identity on every lane (the JVM masks the distance, ``0 & 63 == 0``).

Fix: both emitters forward the surviving operand alone at such sites
(one ``loadArg``, no identity push, no ``lsub``/``lmul``/``land``/
``lor``/``lxor``/shift, no ``l2i`` for folded shifts). The fold
dispatches on primop-name sets mirroring each file's emission table
exactly (``or64#`` folds on the pure path only, matching its switch;
the 64-bit shifts fold on the pure path only, matching its table), and
a number/char-only literal probe (``float``/``double`` bit patterns,
including ``+0.0`` whose raw bits equal ``0L``, never participate; FP
lanes route to ``FloatLaneLowering`` above the fold anyway). ``+#``
is deliberately not folded (``acc + 0`` shapes are load-bearing pins of
earlier slices), zero folds (``x * 0``, ``x & 0``) are out of scope,
``0 - x`` stays a negation, and ``DIV`` sites are untouched (exact
division-by-zero checks preserved). Unlisted names, malformed arities,
and non-identity literals keep the reference path instruction for
instruction, including every fail-closed refusal arm.

Measured over four recursive identity-chain workers (``Int#``,
``Word#``, ``Int64#``, ``Word64#``) pre-fix -> post-fix:
``CodeAttribute.code_length`` 485 -> 449 (int), 485 -> 449 (word),
403 -> 383 (int64), 485 -> 449 (word64): -128 B. Re-baselined by the
binder-slot aliasing and guard hardening after this slice: 449 ->
373 (int), 449 -> 437 (word), 383 -> 371 (int64), 449 -> 437
(word64), with the opcode census below unchanged and byte-identical
workload outputs. The 50 folded
identity sites (14 per 7-op lane times two chains, 8 on the 4-op
int64 lane) each shed their identity push plus their op. Opcode
census over the four ``$pureRec`` methods: ``lsub`` 20 -> 12 (the 8
folded chain subs are gone; the 4 surviving ``n - 1`` countdown
decrements plus the 8 fuel take/refill pairs remain byte-identical,
pinning no over-folding), ``lmul`` 8 -> 0, ``land``/``lor``/``lxor``
6 -> 0 each, ``lshl`` 8 -> 0, ``lshr`` 4 -> 0, ``lushr`` 4 -> 0,
``ladd`` 16 -> 16 (the 8 non-identity step/base adds plus the 8 fuel
restores are byte-identical). The live driver keeps every worker 100%
inside ``$pureRec`` (one pushed frame) with byte-identical outputs to
the native GHC 9.14 oracle (general identity chains plus
minBound/maxBound boundary seeds, where the folded program must
preserve wraparound exactly), and every emitted classfile passes
``ClassFile.verify`` plus ``Loader.check`` plus ``-Xverify:all``.

Scope note: the ``IrV0``/``IrBodyEmitter`` worker path is untouched
(slices 8-20 pins hold -- this slice emits no ``ldc`` there); the
literal loads (slice 23), the comparison tails (slice 22), the FP
lanes, the ``+#`` adds, the ``DIV``/``DIVCONST`` paths, the
``NEGNOT`` ``-1``/``lxor`` shape, and the narrow/mask constants stay
byte-identical by construction (pinned below).

Positive (+): the fold shape exists with its pins on both lowering
paths, the unit matrix below proves both static helpers fold exactly
the identity set (both sides where the operation admits it) and refuse
everything else, the census below proves every identity site is gone
while the decrements and adds survive, the live driver below proves
the folded workers compute exactly the pre-fix values on general
programs (small inputs plus boundary seeds, closure composition over
two chains per worker), the GHC 9.14 differential oracle below proves
byte-identical workload outputs, no benchmark/symbol/workload-constant
special-casing exists in the touched regions, and every emitted
classfile verifies (``ClassFile.verify`` plus ``Loader.check`` plus
``-Xverify:all`` on every run).

Negative (-): ``0 - x`` still emits ``lsub`` (negation, never folded),
``x * 0``/``x * 2``/``x ^ -1`` still emit their op (no zero/non-unit
fold), ``+#`` with ``0`` still emits ``ladd`` (deliberate exclusion),
``x / 0`` still refuses via the guarded DIV path, ``or64#`` still
refuses on the jvmDirect path (the helper returns null so the default
arm still fires), an unknown primop still refuses at admission (no
partial class), ``+0.0``/``-0.0`` double bits never fold a long-lane
op, truncated and non-class bytes measure refused instead of a bogus
zero, a missing method measures absent, and no new flags, system
properties, or environment reads exist in the touched regions.

Regression: the pre-fix shape (bare load/load/op at identity sites --
int worker at 485 B, ``lmul``/``land``/``lor``/``lxor``/``lshl``/
``lshr``/``lushr`` present in ``$pureRec``) is gone -- this file fails
on it (as it does on the 449/449/449/383 intermediate shape) -- while
the non-identity emission (the ``n - 1`` decrements, the
fuel take/refill/restore pairs, the step/base ``ladd`` pairs, the
``==#`` dispatch, the ``lconst``/``ldc`` loads, the
``EmitterSupport`` reference emitters, the slice-18/20
``IrBodyEmitter`` pins, the slice-22/23 census pins, and every refusal
arm) stays intact.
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
IR_BODY_SRC = COMP_SRC / "ir" / "IrBodyEmitter.java"

JAVA_HOME = Path(
    os.environ.get(
        "JAVA_HOME",
        next(
            iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))),
            Path(""),
        ).as_posix(),
    )
)

# Measured post-fix pins over the four $pureRec workers in bind order
# (idI, idW, idI64, idW64; pre-fix -> post-fix -> current): int
# 485 -> 449 -> 373, word 485 -> 449 -> 437, int64 403 -> 383 -> 371,
# word64 485 -> 449 -> 437. The later steps are the binder-slot
# aliasing and guard hardening after this slice; the opcode census
# below is unchanged and the GHC differential oracles stayed
# byte-identical.
PURE_LENS = (371, 373, 437, 437)
CENSUS = {
    "pureRecMethods": 4,
    "jvmDirectMethods": 0,
    "lsub": 12,
    "lmul": 0,
    "land": 0,
    "lor": 0,
    "lxor": 0,
    "lshl": 0,
    "lshr": 0,
    "lushr": 0,
    "ladd": 16,
}

INPUTS = (0, 1, 2, 5, 10)
# Per-lane accumulator seeds: zero plus the unsigned max word
# (signed maxBound on INT/INT64 lanes, maxBound on WORD/WORD64).
SEEDS = ("zero", "max")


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
    utf8: dict[int, str] = {}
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


DRIVER_SRC = r"""// W43 slice 26 probe: compiles four recursive scalar-identity
// workers (Int#/Word#/Int64#/Word64# lanes) through the committed
// pipeline, verifies the class, checks the $pureRec identity-op census
// internally, unit-checks both static fold helpers over the full
// identity/refusal matrix, links each entry, and runs them over
// general inputs plus boundary seeds. Stdout is exactly the TALLY line
// plus the workload lines (the GHC differential compares the workload
// lines byte-for-byte); refusal probes log to stderr. Any failure
// exits nonzero (fail closed, never a guessed value).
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

public final class W43Slice26Driver {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    System.err.println((ok ? "ok slice26: " : "FAIL slice26: ") + name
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
    return new Binder(id, reps, false);
  }

  static Binder localBinder(Ident id, Rep rep) {
    return new Binder(id, List.of(rep), false);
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

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static final List<Rep> INT = List.of(Rep.INT);
  static final List<Rep> WORD = List.of(Rep.WORD);
  static final List<Rep> I64 = List.of(Rep.INT64);
  static final List<Rep> W64 = List.of(Rep.WORD64);

  static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  static Expr laneCase(String op, Arg a, Arg b, List<Rep> lane, String into, Expr rhs) {
    return new CaseE(new OpE(primop(op), List.of(a, b), lane, null),
        localBinder(lid(into), lane), new AltType("prim", 0, null, lane.get(0)),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  // One identity site: {primop, identity-literal value, side}, where
  // side "R" puts the identity literal second (var, id) and "L" puts
  // it first (id, var). Sub keeps "R" only (0 - x is negation, never
  // folded); shifts keep "R" only (the count). Sites are listed
  // outermost-first: site 0 consumes `acc`, each later site consumes
  // the into bound by the site outside it, and `inner` runs innermost
  // over the final into (so data flows outside-in exactly like the
  // production countdown nests its cases).
  static Expr chain(List<Rep> lane, Arg acc, String[][] sites,
      java.util.function.Function<String, Lit> lit,
      String pfx, String name, Expr inner) {
    Expr e = inner;
    for (int i = sites.length - 1; i >= 0; i--) {
      // Shift counts are Int# on every lane (admission proves the
      // count kind is INT); all other identity literals are lane
      // typed. Every shift primop name contains "Shift".
      Lit id = sites[i][0].contains("Shift")
          ? intLit(sites[i][1]) : lit.apply(sites[i][1]);
      boolean idOnRhs = "R".equals(sites[i][2]);
      Arg varOperand = (i == 0) ? acc
          : new VarArg(lid(pfx + (i - 1) + name));
      Arg a = idOnRhs ? varOperand : new LitArg(id);
      Arg b = idOnRhs ? new LitArg(id) : varOperand;
      e = laneCase(sites[i][0], a, b, lane, pfx + i + name, e);
    }
    return e;
  }

  // Recursive identity-chain worker over one lane:
  //   f n acc = if n == 0 then base(acc) else f (n-1) (step(acc))
  // where step(acc) = chain(acc) + s0 and base(acc) = chain(acc) + l0,
  // and chain threads acc through every lane identity in `sites`.
  // Value: f(n, acc) = acc + s0*n + l0 (mod 2^64). The two chains use
  // distinct binder prefixes so no scope is shared.
  static Bind identityWorker(String module, String name, List<Rep> lane,
      java.util.function.Function<String, Lit> lit,
      String addOp, String s0, String l0, String[][] sites) {
    Ident f = gid("u", module, name);
    Ident n = lid("n" + name);
    Ident acc = lid("a" + name);
    Ident n1 = lid("n1" + name);
    // The chain result is the innermost into (built last, evaluated
    // last); the step/base tails consume it.
    String cTop = "c" + (sites.length - 1) + name;
    String dTop = "d" + (sites.length - 1) + name;
    Expr stepTail = laneCase(addOp, new VarArg(lid(cTop)),
        new LitArg(lit.apply(s0)), lane, "s1" + name,
        new App(f, List.of(new VarArg(n1), new VarArg(lid("s1" + name)))));
    Expr step = chain(lane, new VarArg(acc), sites, lit, "c", name, stepTail);
    Expr baseTail = laneCase(addOp, new VarArg(lid(dTop)),
        new LitArg(lit.apply(l0)), lane, "b1" + name,
        new App(lid("b1" + name), List.of()));
    Expr base = chain(lane, new VarArg(acc), sites, lit, "d", name, baseTail);
    // NOTE: the countdown decrement is always -# on INT n (rhs 1:
    // never an identity fold, pinning no over-folding).
    Expr done = new CaseE(new OpE(primop("-#"),
        List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), step)));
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
    binds.add(identityWorker(module, "idI", INT, W43Slice26Driver::intLit,
        "+#", "2", "3",
        new String[][] {
          {"-#", "0", "R"}, {"*#", "1", "L"}, {"andI#", "-1", "R"},
          {"orI#", "0", "L"}, {"xorI#", "0", "R"},
          {"uncheckedIShiftL#", "0", "R"}, {"uncheckedIShiftRA#", "0", "R"}}));
    binds.add(identityWorker(module, "idW", WORD, W43Slice26Driver::wordLit,
        "plusWord#", "2", "3",
        new String[][] {
          {"minusWord#", "0", "R"}, {"timesWord#", "1", "R"},
          {"and#", "18446744073709551615", "L"},
          {"or#", "0", "R"}, {"xor#", "0", "L"},
          {"uncheckedShiftL#", "0", "R"}, {"uncheckedShiftRL#", "0", "R"}}));
    binds.add(identityWorker(module, "idI64", I64, W43Slice26Driver::i64Lit,
        "plusInt64#", "2", "3",
        new String[][] {
          {"subInt64#", "0", "R"}, {"timesInt64#", "1", "L"},
          {"uncheckedIShiftL64#", "0", "R"}, {"uncheckedIShiftRA64#", "0", "R"}}));
    binds.add(identityWorker(module, "idW64", W64, W43Slice26Driver::w64Lit,
        "plusWord64#", "2", "3",
        new String[][] {
          {"subWord64#", "0", "R"}, {"timesWord64#", "1", "R"},
          {"and64#", "18446744073709551615", "L"},
          {"or64#", "0", "R"}, {"xor64#", "0", "L"},
          {"uncheckedShiftL64#", "0", "R"}, {"uncheckedShiftRL64#", "0", "R"}}));
    String[][] gos = {
      {"goI", "idI", "int", "0"},
      {"goW", "idW", "word", "0"},
      {"goI64", "idI64", "int64", "0"},
      {"goW64", "idW64", "word64", "0"},
      {"goIB", "idI", "int", "9223372036854775807"},
      {"goWB", "idW", "word", "18446744073709551615"},
      {"goI64B", "idI64", "int64", "9223372036854775807"},
      {"goW64B", "idW64", "word64", "18446744073709551615"},
    };
    for (String[] g : gos) {
      Ident tgt = gid("u", module, g[1]);
      Ident gn = lid("g" + g[0]);
      List<Rep> res = switch (g[2]) {
        case "word" -> WORD;
        case "int64" -> I64;
        case "word64" -> W64;
        default -> INT;
      };
      Lit accLit = switch (g[2]) {
        case "word" -> wordLit(g[3]);
        case "int64" -> i64Lit(g[3]);
        case "word64" -> w64Lit(g[3]);
        default -> intLit(g[3]);
      };
      Expr goBody = new CaseE(new App(tgt, List.of(new VarArg(gn), new LitArg(accLit))),
          localBinder(lid("gr" + g[0]), res),
          new AltType("prim", 0, null, res.get(0)),
          List.of(new Alt("default", null, null, List.of(), new App(lid("gr" + g[0]), List.of()))));
      binds.add(fun(gid("u", module, g[0]), List.of(localBinder(gn, INT)), res, goBody));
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
      case "word", "word64" -> Long.toUnsignedString(f.w[0]);
      default -> Long.toString(f.w[0]);
    };
  }

  // Unit matrix over both static fold helpers: fold exactly the
  // identity set (both operand sides where the operation admits it),
  // refuse everything else. Any failure exits nonzero via FAILURES.
  static void helperChecks() {
    VarArg v = new VarArg(lid("hv"));
    LitArg zero = new LitArg(intLit("0"));
    LitArg one = new LitArg(intLit("1"));
    LitArg two = new LitArg(intLit("2"));
    LitArg neg1 = new LitArg(intLit("-1"));
    LitArg wzero = new LitArg(wordLit("0"));
    LitArg wmax = new LitArg(wordLit("18446744073709551615"));
    LitArg dzero = new LitArg(new Lit("double", null, null,
        String.format("%016x", Double.doubleToRawLongBits(0.0)), null, null, null, null));
    List<Arg> lone = List.<Arg>of(v);
    // --- PureWorkerLowering: fold exactly the identity set.
    check("pure.sub.rhs0",
        PureWorkerLowering.binaryIdentitySurvivor("-#", List.<Arg>of(v, zero)) == v, "");
    check("pure.sub.lhs0.neg",
        PureWorkerLowering.binaryIdentitySurvivor("-#", List.<Arg>of(zero, v)) == null, "");
    check("pure.sub.rhs1",
        PureWorkerLowering.binaryIdentitySurvivor("-#", List.<Arg>of(v, one)) == null, "");
    check("pure.subWord64.rhs0",
        PureWorkerLowering.binaryIdentitySurvivor("subWord64#", List.<Arg>of(v, wzero)) == v, "");
    check("pure.mul.lhs1",
        PureWorkerLowering.binaryIdentitySurvivor("*#", List.<Arg>of(one, v)) == v, "");
    check("pure.mul.rhs1",
        PureWorkerLowering.binaryIdentitySurvivor("timesWord#",
            List.<Arg>of(v, new LitArg(wordLit("1")))) == v, "");
    check("pure.mul.rhs0.noZeroFold",
        PureWorkerLowering.binaryIdentitySurvivor("*#", List.<Arg>of(v, zero)) == null, "");
    check("pure.mul.rhs2",
        PureWorkerLowering.binaryIdentitySurvivor("*#", List.<Arg>of(v, two)) == null, "");
    check("pure.and.rhsM1",
        PureWorkerLowering.binaryIdentitySurvivor("andI#", List.<Arg>of(v, neg1)) == v, "");
    check("pure.and.lhsM1",
        PureWorkerLowering.binaryIdentitySurvivor("and64#", List.<Arg>of(wmax, v)) == v, "");
    check("pure.and.rhs0.noZeroFold",
        PureWorkerLowering.binaryIdentitySurvivor("and#", List.<Arg>of(v, wzero)) == null, "");
    check("pure.or.lhs0",
        PureWorkerLowering.binaryIdentitySurvivor("orI#", List.<Arg>of(zero, v)) == v, "");
    check("pure.or.rhs0",
        PureWorkerLowering.binaryIdentitySurvivor("or64#", List.<Arg>of(v, wzero)) == v, "");
    check("pure.xor.rhs0",
        PureWorkerLowering.binaryIdentitySurvivor("xorI#", List.<Arg>of(v, zero)) == v, "");
    check("pure.xor.rhsM1.noFold",
        PureWorkerLowering.binaryIdentitySurvivor("xor#", List.<Arg>of(v, wmax)) == null, "");
    check("pure.add.rhs0.excluded",
        PureWorkerLowering.binaryIdentitySurvivor("+#", List.<Arg>of(v, zero)) == null, "");
    check("pure.plusWord.rhs0.excluded",
        PureWorkerLowering.binaryIdentitySurvivor("plusWord#", List.<Arg>of(v, wzero)) == null, "");
    check("pure.div.untouched",
        PureWorkerLowering.binaryIdentitySurvivor("quotInt#", List.<Arg>of(v, zero)) == null, "");
    check("pure.rem.untouched",
        PureWorkerLowering.binaryIdentitySurvivor("remWord#",
            List.<Arg>of(v, new LitArg(wordLit("1")))) == null, "");
    check("pure.unknown",
        PureWorkerLowering.binaryIdentitySurvivor("bogus#", List.<Arg>of(v, zero)) == null, "");
    check("pure.arity",
        PureWorkerLowering.binaryIdentitySurvivor("-#", lone) == null, "");
    check("pure.fpBits0.or",
        PureWorkerLowering.binaryIdentitySurvivor("or#", List.<Arg>of(v, dzero)) == null, "");
    check("pure.fpBits0.sub",
        PureWorkerLowering.binaryIdentitySurvivor("-#", List.<Arg>of(v, dzero)) == null, "");
    check("pure.shift.zero",
        PureWorkerLowering.isShiftByZero(List.<Arg>of(v, zero)), "");
    check("pure.shift.one",
        !PureWorkerLowering.isShiftByZero(List.<Arg>of(v, one)), "");
    check("pure.shift.fpBits0",
        !PureWorkerLowering.isShiftByZero(List.<Arg>of(v, dzero)), "");
    check("pure.shift.arity", !PureWorkerLowering.isShiftByZero(lone), "");
    // --- JvmDirectWorkerLowering: same discipline, its own table.
    check("direct.sub.rhs0",
        JvmDirectWorkerLowering.binaryIdentitySurvivor("minusWord#", List.<Arg>of(v, wzero)) == v,
        "");
    check("direct.mul.lhs1",
        JvmDirectWorkerLowering.binaryIdentitySurvivor("timesInt64#", List.<Arg>of(one, v)) == v,
        "");
    check("direct.and.lhsM1",
        JvmDirectWorkerLowering.binaryIdentitySurvivor("and#", List.<Arg>of(wmax, v)) == v, "");
    check("direct.or.rhs0",
        JvmDirectWorkerLowering.binaryIdentitySurvivor("or#", List.<Arg>of(v, wzero)) == v, "");
    check("direct.or64.refused",
        JvmDirectWorkerLowering.binaryIdentitySurvivor("or64#", List.<Arg>of(v, wzero)) == null,
        "");
    check("direct.xor.rhs0",
        JvmDirectWorkerLowering.binaryIdentitySurvivor("xor64#", List.<Arg>of(v, wzero)) == v,
        "");
    check("direct.add.excluded",
        JvmDirectWorkerLowering.binaryIdentitySurvivor("plusWord64#", List.<Arg>of(v, wzero))
            == null,
        "");
    check("direct.unknown",
        JvmDirectWorkerLowering.binaryIdentitySurvivor("bogus#", List.<Arg>of(v, zero)) == null,
        "");
    check("direct.shift.admitted",
        JvmDirectWorkerLowering.isAdmittedShiftByZero("uncheckedShiftL#", List.<Arg>of(v, zero)),
        "");
    check("direct.shift.unadmitted64",
        !JvmDirectWorkerLowering.isAdmittedShiftByZero("uncheckedShiftL64#",
            List.<Arg>of(v, zero)),
        "");
    check("direct.shift.one",
        !JvmDirectWorkerLowering.isAdmittedShiftByZero("uncheckedShiftL#",
            List.<Arg>of(v, one)),
        "");
    check("direct.shift.unknown",
        !JvmDirectWorkerLowering.isAdmittedShiftByZero("bogusShift#", List.<Arg>of(v, zero)),
        "");
  }

  public static void main(String[] args) throws Exception {
    Path work = Path.of(args[0]);
    Files.createDirectories(work);
    String module = "W43Slice26Worker";
    Codegen cg = compileDoc(workerDoc(module));
    byte[] bytes = cg.compile();
    String dotted = cg.className.replace('/', '.');
    Path out = work.resolve(cg.className + ".class");
    Files.createDirectories(out.getParent());
    Files.write(out, bytes);
    check("worker module compiles", true, "");

    int recs = 0;
    int directs = 0;
    int lsub = 0;
    int lmul = 0;
    int land = 0;
    int lor = 0;
    int lxor = 0;
    int lshl = 0;
    int lshr = 0;
    int lushr = 0;
    int ladd = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String nm = m.methodName().stringValue();
      if (nm.contains("$pureRec")) {
        recs++;
        if (!m.code().isEmpty()) {
          for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
            if (el instanceof Instruction ins) {
              switch (ins.opcode()) {
                case LSUB -> lsub++;
                case LMUL -> lmul++;
                case LAND -> land++;
                case LOR -> lor++;
                case LXOR -> lxor++;
                case LSHL -> lshl++;
                case LSHR -> lshr++;
                case LUSHR -> lushr++;
                case LADD -> ladd++;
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
    check("exactly four $pureRec workers", recs == 4, "n=" + recs);
    check("no $jvmDirect worker here", directs == 0, "n=" + directs);
    System.out.println("TALLY pureRecMethods=" + recs + " jvmDirectMethods=" + directs
        + " lsub=" + lsub + " lmul=" + lmul
        + " land=" + land + " lor=" + lor + " lxor=" + lxor
        + " lshl=" + lshl + " lshr=" + lshr + " lushr=" + lushr
        + " ladd=" + ladd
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

    // Runs: {label, entry, argRep, resultRep}. Lane workers run through
    // their go wrappers (entry bridge -> $pure -> $pureRec, one pushed
    // frame). Each go bakes its accumulator seed (zero or maxBound), so
    // the boundary seeds prove the identities preserve wraparound.
    String[][] runs = {
      {"goI", "goI", "int", "int"},
      {"goW", "goW", "int", "word"},
      {"goI64", "goI64", "int", "int64"},
      {"goW64", "goW64", "int", "word64"},
      {"goIB", "goIB", "int", "int"},
      {"goWB", "goWB", "int", "word"},
      {"goI64B", "goI64B", "int", "int64"},
      {"goW64B", "goW64B", "int", "word64"},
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
    }
    check("every run pushes exactly one frame", true, "");

    helperChecks();

    // Negative: an unknown primop refuses at admission
    // (fail closed, never a partial class).
    try {
      List<Bind> bogus = new ArrayList<>();
      bogus.add(identityWorker("W43Slice26Bogus", "bogus", INT, W43Slice26Driver::intLit,
          "+#", "2", "3",
          new String[][] {{"==bogus#", "0", "R"}}));
      compileDoc(new Doc("u", "W43Slice26Bogus", List.of(), List.of(new BindGroup(true, bogus)),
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

GHC_SRC = r"""-- W43 slice 26 oracle: the same identity chains over the same
-- lanes, seeds, and inputs. The JVM workers must print byte-identical
-- lines (values agree mod 2^64, printed signed on INT/INT64 lanes and
-- unsigned on WORD/WORD64 lanes).
import Data.Bits (Bits(..))

chainI :: Int -> Int
chainI acc =
  let t1 = acc - 0
      t2 = 1 * t1
      t3 = t2 .&. (-1)
      t4 = 0 .|. t3
      t5 = t4 `xor` 0
      t6 = t5 `shiftL` 0
      t7 = t6 `shiftR` 0
  in t7
idI :: Int -> Int -> Int
idI n acc = if n == 0 then chainI acc + 3 else idI (n - 1) (chainI acc + 2)

chainW :: Word -> Word
chainW acc =
  let t1 = acc - 0
      t2 = t1 * 1
      t3 = complement 0 .&. t1
      t4 = t3 .|. 0
      t5 = 0 `xor` t4
      t6 = t5 `shiftL` 0
      t7 = t6 `shiftR` 0
  in t7
idW :: Int -> Word -> Word
idW n acc = if n == 0 then chainW acc + 3 else idW (n - 1) (chainW acc + 2)

chainI64 :: Int64 -> Int64
chainI64 acc =
  let t1 = acc - 0
      t2 = 1 * t1
      t3 = t2 `shiftL` 0
      t4 = t3 `shiftR` 0
  in t4
idI64 :: Int -> Int64 -> Int64
idI64 n acc = if n == 0 then chainI64 acc + 3 else idI64 (n - 1) (chainI64 acc + 2)

chainW64 :: Word64 -> Word64
chainW64 acc =
  let t1 = acc - 0
      t2 = t1 * 1
      t3 = complement 0 .&. t1
      t4 = t3 .|. 0
      t5 = 0 `xor` t4
      t6 = t5 `shiftL` 0
      t7 = t6 `shiftR` 0
  in t7
idW64 :: Int -> Word64 -> Word64
idW64 n acc = if n == 0 then chainW64 acc + 3 else idW64 (n - 1) (chainW64 acc + 2)

main :: IO ()
main = do
  mapM_ (\n -> putStrLn ("w goI " ++ show n ++ " = " ++ show (idI n 0))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goW " ++ show n ++ " = " ++ show (idW n 0))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goI64 " ++ show n ++ " = " ++ show (idI64 n 0))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goW64 " ++ show n ++ " = " ++ show (idW64 n 0))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goIB " ++ show n ++ " = " ++ show (idI n maxBound))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goWB " ++ show n ++ " = " ++ show (idW n maxBound))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goI64B " ++ show n ++ " = " ++ show (idI64 n maxBound))) [0, 1, 2, 5, 10 :: Int]
  mapM_ (\n -> putStrLn ("w goW64B " ++ show n ++ " = " ++ show (idW64 n maxBound))) [0, 1, 2, 5, 10 :: Int]
"""

# Needed for the oracle above (Data.Int / Data.Word live in base).
GHC_SRC = "import Data.Int (Int64)\nimport Data.Word (Word64)\n" + GHC_SRC


def _build_driver(work: Path, compiler: Path, rts: Path) -> tuple[Path, Path]:
    """Compile the embedded driver; return (classes_dir, emit_dir)."""
    javac = _java_bin("javac")
    if javac is None:
        raise unittest.SkipTest("needs a JDK (javac)")
    src = work / "W43Slice26Driver.java"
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
           "ghcjvm.compiler.W43Slice26Driver", str(emit_dir)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class Slice26StaticShape(unittest.TestCase):
    """Positive (+): the fold shape exists with its pins on both paths."""

    BANNED_NAMES = (
        "nofib", "NoFib", "benchmark", "Benchmark",
        "word-bitops", "divmod", "bernoulli", "sieve",
        "fusion", "s0-managed",
    )

    def test_pure_fold_wired_at_binary_and_shift(self) -> None:
        # Regression core: both emission sites route through the
        # identity helpers; the reference path is the else branch.
        # Fails pre-fix (no binaryIdentitySurvivor/isShiftByZero).
        pure = _read(PURE_SRC)
        self.assertIn("Arg survivor = binaryIdentitySurvivor(name, op.args());", pure)
        self.assertIn("if (isShiftByZero(op.args())) {", pure)
        self.assertIn("loadArg(survivor);", pure)
        self.assertIn("emit.accept(m.cb);", pure)

    def test_direct_fold_wired_at_binary_and_shift(self) -> None:
        direct = _read(DIRECT_SRC)
        self.assertIn("Arg survivor = binaryIdentitySurvivor(name, op.args());", direct)
        self.assertIn("if (isAdmittedShiftByZero(name, op.args())) {", direct)

    def _fold_region(self, path: Path) -> str:
        # The exact binaryIdentitySurvivor helper body: from its
        # signature to the next sibling helper. Emission tables and
        # switches below name every primop, so whole-file assertions
        # about fold membership must stay inside this region.
        text = _read(path)
        start = text.index("static Arg binaryIdentitySurvivor(String name,")
        tail = text[start:]
        m = re.search(r"\n  static (?!Arg binaryIdentitySurvivor)", tail)
        self.assertIsNotNone(m, f"fold region end not found in {path.name}")
        assert m is not None
        return tail[: m.start()]

    def test_helpers_cover_all_scalar_identity_sets(self) -> None:
        # Every lane spelling of every identity folds; ladd/div names
        # never appear as fold cases.
        for path in (PURE_SRC, DIRECT_SRC):
            with self.subTest(path=path.name):
                text = _read(path)
                region = self._fold_region(path)
                for names in (('"-#"', '"minusWord#"', '"subInt64#"', '"subWord64#"'),
                              ('"*#"', '"timesWord#"', '"timesInt64#"', '"timesWord64#"'),
                              ('"andI#"', '"and#"', '"and64#"'),
                              ('"orI#"', '"or#"'),
                              ('"xorI#"', '"xor#"', '"xor64#"')):
                    for token in names:
                        self.assertIn(token, region, token)
                self.assertNotIn('"+#"', region)
                self.assertNotIn('"plusWord#"', region)
                self.assertNotIn('"plusInt64#"', region)
                self.assertNotIn('"plusWord64#"', region)
                self.assertNotIn('"quot', region)
                self.assertNotIn('"rem', region)
        pure_region = self._fold_region(PURE_SRC)
        self.assertIn('"or64#"', pure_region)
        # or64# is refused on the jvmDirect path: the helper must not
        # name it, so the default arm still refuses.
        self.assertNotIn('"or64#"', self._fold_region(DIRECT_SRC))

    def test_helpers_probe_number_char_only(self) -> None:
        # FP-bits exclusion: the probes answer null for float/double
        # kinds, so +0.0 (raw bits 0L) can never fold a long-lane op.
        for path in (PURE_SRC, DIRECT_SRC):
            with self.subTest(path=path.name):
                text = _read(path)
                region = text.split("identityWordOrNull")[1]
                self.assertIn('"number"', region)
                self.assertIn('"char"', region)
                self.assertIn("identityWordOrNull", text)
        self.assertIn("FloatLaneLowering", _read(PURE_SRC))

    def _touched_region(self, path: Path) -> str:
        # Exactly the added helpers: from the first slice-26 marker to
        # the next pre-existing member (Scan in pure, SCALAR_OPS in
        # direct). Emission tables and the file tail name every primop
        # and carry older vocabulary (fusion kernels, word-fusion
        # wrappers), so whole-file banned-name assertions would false
        # positive there; the added region itself must stay clean.
        text = _read(path)
        start = text.index("Wave 43 slice 26")
        ends = [text.find(marker, start)
                for marker in ("private static final class Scan",
                               "static final Map<String, SDef> SCALAR_OPS")]
        ends = [idx for idx in ends if idx != -1]
        if not ends:
            raise AssertionError(f"touched region end not found in {path.name}")
        return text[start:min(ends)]

    def test_emit_paths_dispatch_no_immediates(self) -> None:
        # INV-QUAL-006: the fold dispatches on primop names and the
        # identity immediates only (0, 1, -1); no benchmark, symbol,
        # lane, or workload constant participates.
        for path in (PURE_SRC, DIRECT_SRC):
            with self.subTest(path=path.name):
                helper = self._touched_region(path)
                self.assertEqual(re.findall(r"\.imm\(\)", helper), [])
                for token in self.BANNED_NAMES:
                    with self.subTest(token=token):
                        self.assertNotIn(token, helper, token)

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
        for path in (PURE_SRC, DIRECT_SRC):
            helper = self._touched_region(path)
            self.assertNotIn("getProperty", helper)
            self.assertNotIn("getenv", helper)

    def test_neighbor_pins_hold(self) -> None:
        # Pinned out-of-scope emission: DIV/divOp refusal discipline,
        # the NEGNOT -1/xor shape (x ^ -1 is not an identity), the FP
        # binary route, and the fixed non-canonical constants stay.
        pure = _read(PURE_SRC)
        self.assertIn("case DIV ->", pure)
        self.assertIn("m.cb.ldc(-1L);", pure)
        self.assertIn("FloatLaneLowering.emitFpBinary(name, m.cb);", pure)
        self.assertIn("m.cb.ldc(Long.MIN_VALUE);", pure)
        direct = _read(DIRECT_SRC)
        self.assertIn("case DIV ->", direct)
        self.assertIn("divOp(op);", direct)
        self.assertIn("m.cb.ldc(-1L);", direct)
        self.assertIn("m.cb.ldc(0xffL);", direct)


class Slice26DriverMixin:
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
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice26-"))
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
        if "FAIL slice26:" in proc.stderr:
            raise AssertionError(
                "driver helper checks failed:\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}"
            )
        tally = {}
        for line in proc.stdout.splitlines():
            if line.startswith("TALLY "):
                for field in line[len("TALLY "):].split():
                    key, _, value = field.partition("=")
                    tally[key] = value
        for key in ("pureRecMethods", "jvmDirectMethods", "lsub",
                    "lmul", "land", "lor", "lxor", "lshl", "lshr",
                    "lushr", "ladd", "class"):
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


def _model_values() -> list[str]:
    """Reference model: f(n, acc) = acc + 2*n + 3 (mod 2^64)."""
    mask = (1 << 64) - 1
    lanes = (
        ("goI", 0, True), ("goW", 0, False),
        ("goI64", 0, True), ("goW64", 0, False),
        ("goIB", (1 << 63) - 1, True), ("goWB", mask, False),
        ("goI64B", (1 << 63) - 1, True), ("goW64B", mask, False),
    )
    lines = []
    for entry, acc, signed in lanes:
        for n in INPUTS:
            v = (acc + 2 * n + 3) & mask
            if signed and v >= (1 << 63):
                v -= 1 << 64
            lines.append(f"w {entry} {n} = {v}")
    return lines


class Slice26BytecodeMetrics(Slice26DriverMixin, unittest.TestCase):
    """Positive (+): every identity site is a bare survivor load."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_purerec_code_lengths(self) -> None:
        # Int/word/word64 lanes 485 -> 449 -> (373, 437, 437), int64
        # lane 403 -> 383 -> 371 (later steps: binder-slot aliasing
        # plus guard hardening). Fails pre-fix (485/485/403/485) and on
        # the 449/449/449/383 intermediate shape.
        table = _parse_code_lengths(self._emitted_bytes())
        got = sorted(v for k, v in table.items() if "$pureRec" in k)
        self.assertEqual(len(got), 4, f"want 4 $pureRec methods: {sorted(table)}")
        self.assertEqual(got, sorted(PURE_LENS), f"$pureRec lengths={got}")
        for key, value in table.items():
            if "$pureRec" in key:
                self.assertIn(value, PURE_LENS, f"{key}={value}B")

    def test_opcode_census(self) -> None:
        # Pre-fix -> post-fix over the four $pureRec methods:
        # lsub 20 -> 12 (the 8 folded chain subs are gone; the 4
        # surviving n - 1 countdown decrements plus the 8 fuel
        # take/refill pairs pin no over-folding), lmul/land/lor/lxor/
        # lshl/lshr/lushr -> 0, ladd 16 -> 16. Fails pre-fix on every
        # folded opcode.
        tally = type(self).driver_tally
        self.assertEqual(tally["pureRecMethods"], "4")
        self.assertEqual(tally["jvmDirectMethods"], "0")
        for key, want in CENSUS.items():
            if key in ("pureRecMethods",):
                continue
            with self.subTest(op=key):
                self.assertEqual(int(tally[key]), want,
                                 f"{key}={tally[key]} want {want}")

    def test_javap_purerec_no_identity_ops(self) -> None:
        # Independent corroboration of the in-driver ClassFile-API
        # census: javap -c over the same class shows exactly twelve
        # lsub (the 4 decrements plus the 8 fuel take/refill pairs),
        # zero of every other folded op, and the sixteen surviving
        # ladd (8 worker adds plus 8 fuel restores) in $pureRec
        # methods.
        assert type(self).driver_emit is not None
        assert type(self).driver_class is not None
        full = _javap_full(type(self).driver_emit, type(self).driver_class)
        if full is None:
            self.skipTest("needs a JDK (javap) plus emitted classes")
        assert full is not None
        section = _javap_purerec_bodies(full)
        self.assertIn("$pureRec(", section)
        self.assertEqual(len(re.findall(r"\blsub\b", section)), CENSUS["lsub"])
        for op in ("lmul", "land", "lor", "lxor", "lshl", "lshr", "lushr"):
            with self.subTest(op=op):
                self.assertEqual(len(re.findall(rf"\b{op}\b", section)), 0,
                                 f"folded {op} survives in $pureRec")
        self.assertEqual(len(re.findall(r"\bladd\b", section)), CENSUS["ladd"])

    def test_exact_small_values_live(self) -> None:
        # Four lanes times two seeds times five inputs: every folded
        # worker computes exactly the model value live.
        lines = self._workload_lines()
        self.assertEqual(lines, _model_values(),
                         f"workload diverges from model")
        for line in lines:
            self.assertRegex(line, r"^w go\w+B? \d+ = -?\d+$",
                             f"malformed workload line {line!r}")


class Slice26WorkloadOracle(Slice26DriverMixin, unittest.TestCase):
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
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice26-ghc-"))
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

    def test_boundary_wraparound_live(self) -> None:
        # The maxBound seeds prove the folded identities preserve
        # wraparound exactly (maxBound + 2*n + 3 mod 2^64, signed on
        # INT lanes, unsigned on WORD lanes). The n=10 lines wrap past
        # the seed, proving mod-2^64 arithmetic rather than saturation
        # or a trap.
        lines = self._workload_lines()
        got = {}
        for line in lines:
            parts = line.split()
            got[(parts[1], int(parts[2]))] = line.split("= ")[1]
        mask = (1 << 64) - 1
        for entry, acc, signed in (("goIB", (1 << 63) - 1, True),
                                   ("goI64B", (1 << 63) - 1, True),
                                   ("goWB", mask, False),
                                   ("goW64B", mask, False)):
            for n in INPUTS:
                v = (acc + 2 * n + 3) & mask
                if signed and v >= (1 << 63):
                    v -= 1 << 64
                self.assertEqual(got[(entry, n)], str(v),
                                 f"{entry} n={n}")
            self.assertNotEqual(got[(entry, 10)], got[(entry, 0)],
                                f"{entry} never wrapped")


class Slice26Negative(Slice26DriverMixin, unittest.TestCase):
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

    def test_no_helper_failures(self) -> None:
        # The 39-strong helper matrix (fold/no-fold/refusal on both
        # paths) passed inside the driver; any single failure exits
        # the driver nonzero.
        assert type(self).driver_proc is not None
        self.assertNotIn("FAIL slice26:", type(self).driver_proc.stderr)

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


if __name__ == "__main__":
    unittest.main()


