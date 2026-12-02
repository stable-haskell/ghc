# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for W43 slice 22 (canonical comparison-branch tails).

Diagnosis (Wave 43 general compiler optimization, INV-QUAL-006):
both speculative-lowering comparison tails -- ``PureWorkerLowering``
``Emitter.cmpBranch`` and ``JvmDirectWorkerLowering`` ``Emitter.cmpBranch``
-- push their boolean result with a three-byte ``ldc2_w`` plus a
constant-pool ``Long`` entry (``m.cb.ldc(0L)`` / ``m.cb.ldc(1L)``) where
the single-byte ``lconst_0`` / ``lconst_1`` (no pool entry) suffices.
``CodeBuilder.ldc(long)`` always emits ``ldc2_w`` even for ``0L``/``1L``
(verified by disassembly probing on slice 20), so every emitted
comparison pays four dead bytes plus two dead pool slots on both
lowering paths. The reference comparison emitter
``EmitterSupport.compare`` already uses exactly the ``lconst_0`` /
``goto`` / ``lconst_1`` tail, so the two copies are denser-or-equal
copies of one canonical shape.

Fix: both ``cmpBranch`` tails emit ``m.cb.lconst_0()`` /
``m.cb.lconst_1()`` instead of ``m.cb.ldc(0L)`` / ``m.cb.ldc(1L)``,
matching the reference tail instruction for instruction. The dispatch
is unchanged (same branch opcode switch over the same comparison
names, same fail-closed ``default`` refusal); only the two pushed
constants change encoding, and the pushed values are identical for
every program. No benchmark, symbol, lane, or workload constant
participates. Measured ``b0$pureRec`` ``CodeAttribute.code_length``
(pre-fix -> post-fix): 666 -> 614 (-52 B = 13 tails x 2 slots x 2 B);
opcode census over the worker (pre-fix -> post-fix): ``lconst_0``
3 -> 16, ``lconst_1`` 1 -> 14, long ``ldc2_w`` 42 -> 16 (the 16 that
remain are literal operand loads -- comparison/add constants and the
4096 pure quantum -- a different, out-of-scope site). Re-baselined by
later W43 lowering work (slice 23 canonicalizes FP and long literal
loads, slice 26 folds scalar identities, binder-slot aliasing drops
dead case-lane copies): 614 -> 480, ``lconst_0`` 16 -> 21,
``lconst_1`` 14 -> 20, long ``ldc2_w`` 16 -> 5, with byte-identical
workload outputs and the same canonical tail shape.

Scope note: the slice brief names ``MstgToJvmClass.java`` (a
``codegen/`` worker emitter). No such file exists in this worktree
(verified by filename search): the comparison tails live in
``JvmDirectWorkerLowering.java`` and ``PureWorkerLowering.java``
(the ``codegen/`` directory itself does not exist; both files sit
directly under ``compiler/``), over the same ``lcmp`` /
``Long.compareUnsigned`` prefix the reference ``EmitterSupport``
emitters use. Pinned out of scope (neighbors byte-identical or
untouched): the ``IrV0``/``IrBodyEmitter`` worker path (slice 18/20
pins hold -- this slice emits no ``ldc`` there), the literal operand
loads (``ldc2_w // long 5l`` etc. stay ``ldc2_w``), the FP
``emitFpCmp`` prefix, the unsigned ``Long.MIN_VALUE`` bias, and the
``+#`` add chains.

Positive (+): the canonical-tail shape exists with its pins (both
files, all six signed branch lanes plus the word/int64/char lanes),
the opcode census below proves every comparison tail is now
``lconst`` (``javap -c`` corroboration over the same method: 21
``lconst_0`` + 20 ``lconst_1``, 5 remaining long ``ldc2_w`` all
literal loads), the live driver below proves the recursive worker
stays 100% inside ``$pureRec`` (one pushed frame) and computes
exactly the pre-fix values on general inputs (termination plus all
six lanes per iteration, accumulator threading, multi-iteration
loops), the GHC 9.14 differential oracle below proves byte-identical
workload outputs, no benchmark/symbol/workload-constant
special-casing exists in the touched regions, and every emitted
classfile verifies (``ClassFile.verify`` plus ``Loader.check`` plus
``-Xverify:all`` on every run).

Negative (-): an unknown primop refuses fail-closed at admission (no
partial class), a bad comparison name still refuses via the retained
``default`` arms (``Codegen.Failure``), truncated and non-class bytes
measure refused instead of a bogus zero, a missing method measures
absent, and no new flags, system properties, or environment reads
exist in the touched regions (the only ``getProperty`` literals are
the pre-existing ``jvmDirect`` kill switches).

Regression: the pre-fix shape (``m.cb.ldc(0L)`` / ``m.cb.ldc(1L)``
in either ``cmpBranch`` -- pureRec worker at 666 B, 3/1/42 census)
is gone -- this file fails on it (as it does on the intermediate
614 B, 16/14/16 shape) -- while the non-tail emission
(the ``lcmp``/bias prefix, the literal loads, the
``EmitterSupport.compare`` reference, the slice-18/20 ``IrBodyEmitter``
pins, the admission verdicts, and the ``$pureRec``/``goCmp`` linkage
shape) stays intact.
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

# Measured post-fix pins over the $pureRec worker (pre-fix -> post-fix):
# code_length 666 -> 614, lconst_0 3 -> 16, lconst_1 1 -> 14,
# long ldc2_w 42 -> 16. The +13/+13/-26 delta is exactly the 13
# comparison tails (6 + 6 + termination) x 2 slots; the 3/1 residual
# pre-fix lconsts and the 16 remaining ldc2_w are non-tail code.
PURE_LEN = 480
PURE_LCONST0 = 21
PURE_LCONST1 = 20
PURE_LDC2W_LONG = 5

INPUTS = (0, 1, 2, 5, 10, 40)

CORE_LANES = (
    "==#", "/=#", "<#", "<=#", ">#", ">=#",
    "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _cmp_branch_body(text: str) -> str:
    start = text.index("void cmpBranch(String name)")
    end = text.index("/**", start + len("void cmpBranch(String name)"))
    # The PureWorker body ends at the next doc comment; the JvmDirect
    # body ends at the next member doc comment as well.
    return text[start:end]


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
    found = shutil.which("ghc")
    if found:
        return Path(found)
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


DRIVER_SRC = r"""// W43 slice 22 probe: compiles a recursive comparison worker
// (all six signed int lanes plus termination) through the committed
// pipeline, verifies the class, checks the $pureRec opcode census
// internally, links it, and runs it over general inputs. Stdout is
// exactly the TALLY line plus the six workload lines (the GHC
// differential compares the workload lines byte-for-byte); refusal
// probes log to stderr. Any failure exits nonzero (fail closed,
// never a guessed value).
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

public final class W43Slice22Driver {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    System.err.println((ok ? "ok slice22: " : "FAIL slice22: ") + name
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

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static final List<Rep> INT = List.of(Rep.INT);

  static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  static Expr primCase(String op, Arg a, Arg b, String into, Expr rhs) {
    return new CaseE(new OpE(primop(op), List.of(a, b), INT, null),
        localBinder(lid(into), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  // Six-comparison tail over nvar (binders suffixed sfx), then rhs.
  static Expr tailTree(Ident nvar, String sfx, Expr rhs) {
    String[][] cmps = {
      {"==#", "5"}, {"/=#", "1"}, {"<#", "0"},
      {"<=#", "1"}, {">#", "0"}, {">=#", "-1"},
    };
    String[] outs = new String[6];
    for (int i = 0; i < 6; i++) {
      outs[i] = "c" + (i + 1) + sfx;
    }
    Expr acc = rhs;
    for (int i = 5; i >= 1; i--) {
      String out = (i < 5) ? ("t" + (i + 1) + sfx) : ("tail" + sfx);
      String lhs = (i == 1) ? outs[0] : ("t" + i + sfx);
      Expr next = acc;
      acc = primCase("+#", new VarArg(lid(lhs)), new VarArg(lid(outs[i])), out, next);
    }
    for (int i = 5; i >= 0; i--) {
      Expr next = acc;
      acc = primCase(cmps[i][0], new VarArg(nvar), new LitArg(intLit(cmps[i][1])),
          outs[i], next);
    }
    return acc;
  }

  static Doc workerDoc(String module, String primName) {
    Ident cmp = gid("u", module, "cmp");
    Ident n = lid("n");
    Ident accId = lid("acc");
    Expr loopTail = tailTree(lid("n1"), "L",
        primCase("+#", new VarArg(lid("acc")), new VarArg(lid("tailL")), "s",
            new CaseE(new App(cmp, List.of(new VarArg(lid("n1")), new VarArg(lid("s")))),
                localBinder(lid("rL"), INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(lid("rL"), List.of()))))));
    Expr loop = primCase("-#", new VarArg(n), new LitArg(intLit("1")), "n1", loopTail);
    Expr retTail = tailTree(n, "R",
        primCase("+#", new VarArg(accId), new VarArg(lid("tailR")), "r",
            new App(lid("r"), List.of())));
    Expr body = new CaseE(
        new OpE(primop(primName), List.of(new VarArg(n), new LitArg(intLit("0"))),
            INT, null),
        localBinder(lid("t0"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), retTail),
            new Alt("default", null, null, List.of(), loop)));
    Bind cmpBind = fun(cmp, List.of(localBinder(n, INT), localBinder(accId, INT)),
        INT, body);
    Ident go = gid("u", module, "goCmp");
    Ident gn = lid("gn");
    Expr goBody = new CaseE(new App(cmp, List.of(new VarArg(gn), new LitArg(intLit("0")))),
        localBinder(lid("gr"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(lid("gr"), List.of()))));
    Bind goBind = fun(go, List.of(localBinder(gn, INT)), INT, goBody);
    return new Doc("u", module, List.of(),
        List.of(new BindGroup(true, List.of(cmpBind, goBind))), Map.of(), Map.of(),
        Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  public static void main(String[] args) throws Exception {
    Path work = Path.of(args[0]);
    Files.createDirectories(work);
    String module = "W43Slice22Worker";
    Codegen cg = compileDoc(workerDoc(module, "==#"));
    byte[] bytes = cg.compile();
    String dotted = cg.className.replace('/', '.');
    Path out = work.resolve(cg.className + ".class");
    Files.createDirectories(out.getParent());
    Files.write(out, bytes);
    check("worker module compiles", true, "");

    int recs = 0;
    int directs = 0;
    int lconst0 = 0;
    int lconst1 = 0;
    int ldc2w = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String nm = m.methodName().stringValue();
      if (nm.contains("$pureRec")) {
        recs++;
        if (!m.code().isEmpty()) {
          for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
            if (el instanceof Instruction ins) {
              if (ins.opcode() == Opcode.LCONST_0) {
                lconst0++;
              } else if (ins.opcode() == Opcode.LCONST_1) {
                lconst1++;
              } else if (ins.opcode() == Opcode.LDC2_W) {
                ldc2w++;
              }
            }
          }
        }
      }
      if (nm.contains("$jvmDirect")) {
        directs++;
      }
    }
    check("exactly one $pureRec worker", recs == 1, "n=" + recs);
    check("no $jvmDirect worker here", directs == 0, "n=" + directs);
    System.out.println("TALLY pureRecMethods=" + recs + " jvmDirectMethods=" + directs
        + " lconst0=" + lconst0 + " lconst1=" + lconst1 + " ldc2w=" + ldc2w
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
      Admission admission = new Admission(Map.of(module, workerDoc(module, "==#")));
      Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
      Doc doc = workerDoc(module, "==#");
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
      entry = new Linker(files).link(module, "goCmp", 1, List.of("int"), List.of("int"));
      check("entry links", entry != null, "null");
    } catch (Exception e) {
      check("entry links", false, String.valueOf(e));
      System.exit(1);
      return;
    }
    long[] inputs = {0L, 1L, 2L, 5L, 10L, 40L};
    for (long in : inputs) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = in;
      f.next = entry;
      runToDone(f);
      if (f.framesPushed != 1) {
        check("stays inside $pureRec n=" + in, false, "frames=" + f.framesPushed);
        System.exit(1);
      }
      System.out.println("w " + in + " = " + f.w[0]);
    }
    check("stays inside $pureRec (one frame)", true, "");

    // Negative: an unknown comparison primop refuses at admission
    // (fail closed, never a partial class).
    try {
      compileDoc(workerDoc("W43Slice22Bogus", "==bogus#"));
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
f :: Bool -> Int64
f True = 1
f False = 0
tail6 :: Int64 -> Int64
tail6 n = f (n == 5) + f (n /= 1) + f (n < 0) + f (n <= 1) + f (n > 0) + f (n >= -1)
cmp :: Int64 -> Int64 -> Int64
cmp n acc = if n == 0 then acc + tail6 n else cmp (n - 1) (acc + tail6 (n - 1))
main :: IO ()
main = mapM_ (\n -> putStrLn ("w " ++ show n ++ " = " ++ show (cmp n 0)))
  [0, 1, 2, 5, 10, 40 :: Int64]
"""


def _build_driver(work: Path, compiler: Path, rts: Path) -> tuple[Path, Path]:
    """Compile the embedded driver; return (classes_dir, emit_dir)."""
    javac = _java_bin("javac")
    if javac is None:
        raise unittest.SkipTest("needs a JDK (javac)")
    src = work / "W43Slice22Driver.java"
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
           "ghcjvm.compiler.W43Slice22Driver", str(emit_dir)]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class Slice22StaticShape(unittest.TestCase):
    """Positive (+): the canonical-tail shape exists with its pins."""

    BANNED_NAMES = (
        "nofib", "NoFib", "benchmark", "Benchmark",
        "word-bitops", "divmod", "bernoulli", "sieve",
        "fusion", "s0-managed",
    )

    def test_both_tails_use_lconst(self) -> None:
        # Regression core: pre-fix each cmpBranch pushed its booleans
        # with m.cb.ldc(0L) / m.cb.ldc(1L) (ldc2_w). Both tails now
        # emit lconst_0 / lconst_1; no bare long 0/1 load remains in
        # either file. Fails pre-fix (ldc sites, no lconst tails).
        for path in (PURE_SRC, DIRECT_SRC):
            with self.subTest(path=path.name):
                text = _read(path)
                body = _cmp_branch_body(text)
                self.assertIn("m.cb.lconst_0();", body)
                self.assertIn("m.cb.lconst_1();", body)
                self.assertNotIn("m.cb.ldc(0L);", text)
                self.assertNotIn("m.cb.ldc(1L);", text)

    def test_tails_match_reference_shape(self) -> None:
        # The fixed tails are instruction-identical to the reference
        # EmitterSupport.compare tail (lconst_0 / goto / lconst_1),
        # which is unchanged by this slice.
        ref = _read(SUPPORT_SRC)
        start = ref.index("A comparison yielding Int# 1 when")
        window = ref[start:start + 800]
        self.assertIn("cb.lconst_0();", window)
        self.assertIn("cb.lconst_1();", window)
        self.assertIn("cb.goto_(done);", window)
        self.assertIn("cb.lstore(r[0]);", window)
        self.assertNotIn("cb.ldc(0L);", window)

    def test_all_core_lanes_still_route(self) -> None:
        # The branch switches are untouched: every core comparison
        # name still reaches the canonical tail on both paths.
        for path in (PURE_SRC, DIRECT_SRC):
            with self.subTest(path=path.name):
                body = _cmp_branch_body(path.read_text(encoding="utf-8"))
                for lane in CORE_LANES:
                    with self.subTest(lane=lane):
                        self.assertIn('"' + lane + '"', body)

    def test_bad_comparison_still_refuses(self) -> None:
        # Fail-closed default arms are retained on both paths.
        self.assertIn(
            'throw new Codegen.Failure("pure worker: bad comparison "',
            _read(PURE_SRC))
        self.assertIn(
            'throw new Codegen.Failure("jvmDirect: bad comparison "',
            _read(DIRECT_SRC))

    def test_emit_paths_dispatch_no_immediates(self) -> None:
        # INV-QUAL-006: the tails dispatch on the comparison name
        # only -- no immediate, benchmark, symbol, or workload
        # constant participates, and the pushed constants are the
        # fixed 0L/1L booleans, never a workload literal.
        for path in (PURE_SRC, DIRECT_SRC):
            with self.subTest(path=path.name):
                body = _cmp_branch_body(path.read_text(encoding="utf-8"))
                self.assertEqual(re.findall(r"\.imm\(\)", body), [])
                for token in self.BANNED_NAMES:
                    with self.subTest(token=token):
                        self.assertNotIn(token, body, token)

    def test_no_new_flags_or_properties(self) -> None:
        # No flag sprawl: the only getProperty literals in either
        # file are the pre-existing jvmDirect debug/trace switches
        # (the kill switches read through named constants); no
        # getenv, no new -Dghcjvm reads anywhere near the tails.
        lits = set(re.findall(r"getProperty\(\"([^\"]+)\"\)",
                              _read(DIRECT_SRC) + _read(PURE_SRC)))
        self.assertEqual(lits, {"jvmDirect.debug", "jvmDirect.trace"})
        self.assertIn('"ghcjvm.codegen.jvmDirect"', _read(DIRECT_SRC))
        self.assertNotIn("getenv", _read(DIRECT_SRC))
        self.assertNotIn("getenv", _read(PURE_SRC))
        for path in (PURE_SRC, DIRECT_SRC):
            with self.subTest(path=path.name):
                body = _cmp_branch_body(path.read_text(encoding="utf-8"))
                self.assertNotIn("getProperty", body)
                self.assertNotIn("getenv", body)
                self.assertNotIn("-Dghcjvm", body)

    def test_neighbor_pins_hold(self) -> None:
        # Pinned out-of-scope boundary: the slice-20 IrBodyEmitter
        # zero loader is untouched (this slice emits no ldc there),
        # and the unsigned-bias / FP prefixes keep their shape.
        self.assertIn("if (v == 0L) {", _read(IR_BODY_SRC))
        self.assertIn("cb.lconst_0();", _read(IR_BODY_SRC))
        pure = _read(PURE_SRC)
        self.assertIn("m.cb.ldc(Long.MIN_VALUE);", pure)
        self.assertIn("FloatLaneLowering.emitFpCmp", pure)
        direct = _read(DIRECT_SRC)
        self.assertIn("Long.compareUnsigned", direct)


class Slice22DriverMixin:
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
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice22-"))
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
        for key in ("pureRecMethods", "jvmDirectMethods", "lconst0",
                    "lconst1", "ldc2w", "class"):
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


class Slice22BytecodeMetrics(Slice22DriverMixin, unittest.TestCase):
    """Positive (+): every comparison tail is lconst; the worker shrinks."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def test_purerec_code_length(self) -> None:
        # 666 B pre-fix -> 614 B post-fix -> 480 B current (later
        # lowering work: 13 tails x 2 slots x 2 B, then slices 23/26
        # plus binder-slot aliasing). Fails pre-fix (666) and on the
        # 614 B intermediate shape.
        table = _parse_code_lengths(self._emitted_bytes())
        key = next((k for k in table if "$pureRec" in k), None)
        self.assertIsNotNone(key, f"no $pureRec method in {sorted(table)}")
        assert key is not None
        self.assertEqual(table[key], PURE_LEN,
                         f"$pureRec {key}={table[key]}B want {PURE_LEN}B")

    def test_opcode_census(self) -> None:
        # 3 -> 16 -> 21 lconst_0, 1 -> 14 -> 20 lconst_1,
        # 42 -> 16 -> 5 long ldc2_w. Fails pre-fix on all three counts
        # and on the 16/14/16 intermediate shape.
        tally = type(self).driver_tally
        self.assertEqual(tally["pureRecMethods"], "1")
        self.assertEqual(tally["jvmDirectMethods"], "0")
        self.assertEqual(int(tally["lconst0"]), PURE_LCONST0,
                         f"lconst0={tally['lconst0']}")
        self.assertEqual(int(tally["lconst1"]), PURE_LCONST1,
                         f"lconst1={tally['lconst1']}")
        self.assertEqual(int(tally["ldc2w"]), PURE_LDC2W_LONG,
                         f"ldc2w={tally['ldc2w']}")

    def test_javap_purerec_tails_lconst(self) -> None:
        # Independent corroboration of the in-driver ClassFile-API
        # census: javap -c over the same method shows the same
        # 21/20/5 split, and every branch tail ends on lconst.
        assert type(self).driver_emit is not None
        assert type(self).driver_class is not None
        section = _javap_section(type(self).driver_emit,
                                 type(self).driver_class, "$pureRec(")
        if section is None:
            self.skipTest("needs a JDK (javap) plus emitted classes")
        assert section is not None
        self.assertEqual(section.count("lconst_0"), PURE_LCONST0)
        self.assertEqual(section.count("lconst_1"), PURE_LCONST1)
        self.assertEqual(len(re.findall(r"ldc2_w\s+#\d+\s+// long", section)),
                         PURE_LDC2W_LONG)
        # Every conditional branch in the worker resolves to a
        # canonical tail: an if<xx> is always followed (before the
        # next label target) by lconst_0, goto, lconst_1.
        tails = re.findall(
            r"if(?:eq|ne|lt|le|gt|ge)\s+\d+\n(?:.*\n)*?\s+\d+: lconst_0\n"
            r"\s+\d+: goto\s+\d+\n\s+\d+: lconst_1\n",
            section)
        self.assertGreaterEqual(len(tails), 13,
                                f"only {len(tails)} canonical tails")

    def test_worker_returns_raw_long(self) -> None:
        # The $pureRec linkage shape is unchanged: the worker still
        # returns a raw long (no boxing) with the same parameters.
        table = _parse_code_lengths(self._emitted_bytes())
        key = next((k for k in table if "$pureRec" in k), None)
        self.assertIsNotNone(key, f"no $pureRec method in {sorted(table)}")
        assert key is not None
        self.assertTrue(key.endswith(")J"),
                        f"worker no longer returns raw long: {key}")

    def test_exact_small_values_live(self) -> None:
        # The six workload lines exist and are well-formed; exact
        # values are pinned by the GHC differential below.
        lines = self._workload_lines()
        self.assertEqual(len(lines), len(INPUTS))
        for line, want_in in zip(lines, INPUTS):
            match = re.fullmatch(r"w (-?\d+) = (-?\d+)", line)
            self.assertIsNotNone(match, f"malformed workload line {line!r}")
            assert match is not None
            self.assertEqual(int(match.group(1)), want_in)


class Slice22WorkloadOracle(Slice22DriverMixin, unittest.TestCase):
    """Positive (+): the worker matches native GHC 9.14 exactly."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._ensure_driver()

    def _ghc_stdout(self) -> str:
        ghc = _find_ghc()
        if ghc is None:
            self.skipTest("needs the native GHC 9.14 oracle")
        assert ghc is not None
        work = Path(tempfile.mkdtemp(prefix="wo-w43-slice22-ghc-"))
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

    def test_workload_lines_wellformed(self) -> None:
        for line in self._workload_lines():
            self.assertRegex(line, r"^w -?\d+ = -?\d+$")


class Slice22Negative(Slice22DriverMixin, unittest.TestCase):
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
