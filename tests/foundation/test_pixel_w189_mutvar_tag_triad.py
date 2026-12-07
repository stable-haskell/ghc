# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel mutvar/NAND/tagToEnum slice (w189-04).

``MutVarFamily`` served all eight emitters (``newMutVar#``, ``readMutVar#``,
``writeMutVar#``, ``casMutVar#``, ``reallyUnsafePtrEquality#``,
``atomicSwapMutVar#``, ``atomicModifyMutVar2#``, ``atomicModifyMutVar_#``)
through a ``checked()`` guard whose cold ``refuseArity`` builder assembled
its diagnostic with ``+`` (``invokedynamic`` string concat), unlike the
``ArrayFamily``/``MVarFamily``/``StmFamily`` B3 precedent the w183 triad
pins (``.concat`` chains, never ``+`` in the builder). ``TagToEnumFamily``
pinned only the single-argument arity at its family gate: a wrong op name
sailed past the family into ``Codegen`` (which failed with the deeper
``without result_tycon`` diagnostic), and a non-lifted ``resultReps``
relied entirely on the deeper ``Codegen`` check instead of refusing with
family attribution. ``NandFamily``'s refusing emitters used the same
``+`` assembly. The fix moves both refusal builders to ``.concat``
(message-identical; pinned reflective ``refuseArity`` and
``must be emitted by Codegen`` contracts unchanged) and pins the
``tagToEnum#`` op name plus the ``[LIFTED]`` result lane at the family
gate ahead of the ``Codegen`` lowering (which keeps owning the
constructor-table resolution and the ``0 <= t < n`` bounds-checked
jump-table with ``raise#`` on out-of-range tags). Valid arities, valid
shapes, and valid lanes emit and run byte-identically.

* Regression: the exact failing-first reproducers — the ``.concat``
  source shape of both refusal builders (pre-fix they used ``+``);
  truncated slot arrays for every mutvar row (incl. the concurrent
  ``casMutVar#``/``atomicModifyMutVar2#``) refuse with
  ``IllegalArgumentException`` naming the op and the arity; a wrong-name
  ``tagToEnum#`` op now refuses with the arity diagnostic at the family
  gate (pre-fix: ``without result_tycon`` from deeper ``Codegen``); and a
  non-lifted ``tagToEnum#`` result now refuses with the family-attributed
  ``refuses non-lifted result`` diagnostic (pre-fix: the deeper
  ``declares a non-lifted result`` wording).
* Positive (+): valid slot shapes emit without refusal; valid edge
  programs run exactly — ``MutVar`` read/write/CAS-flag/swap/modify
  round-trips with GHC flag polarity (``0`` swapped, ``1`` no swap, result
  is the final cell value), single-CX NAND steps (``new = ~(old &
  operand)``, OLD witness, lost race returns the live witness and stores
  nothing), and the repo ``NandEmitCheck``/``MutVarAtomicEmitCheck``/
  ``CompilerFamiliesAuditCheck`` legs stay green.
* Negative (-): corrupt schedules refuse fail-closed — oversized and
  empty slot arrays on every mutvar row; ``fetchNandWordAddr#`` on a null
  carrier; past-end and negative ``fetchNandIntArray#`` element indices;
  and non-lifted ``tagToEnum#`` results.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MUTVAR_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "MutVarFamily.java")
NAND_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "NandFamily.java")
TAGTOENUM_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "TagToEnumFamily.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State# is zero-width and elided from both arrays).
MUTVAR_ROWS = {
    "newMutVar#": (1, 1),
    "readMutVar#": (1, 1),
    "writeMutVar#": (2, 0),
    "casMutVar#": (3, 2),
    "reallyUnsafePtrEquality#": (2, 1),
    "atomicSwapMutVar#": (2, 1),
    "atomicModifyMutVar2#": (2, 2),
    "atomicModifyMutVar_#": (2, 2),
}

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.AtomicNandOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

public final class W189MutVarTagProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w189-mutvar-tag: " + name);
    } else {
      System.out.println("FAIL w189-mutvar-tag: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static int[] slots(int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = i;
    }
    return s;
  }

  static Primops.Emitter mutvarEmitter(String op) {
    Primops.Emitter e = new MutVarFamily().emitters().get(op);
    if (e == null) {
      throw new IllegalStateException("missing mutvar emitter: " + op);
    }
    return e;
  }

  static void regressionArity(String op, int args, int results) {
    Primops.Emitter e = mutvarEmitter(op);
    int useArgs = args - 1;
    String verdict;
    try {
      ClassDesc cd = ClassDesc.of("w189.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(useArgs), slots(results));
            cb.return_();
          }));
      verdict = "no-throw";
    } catch (IllegalArgumentException expected) {
      verdict = "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check(verdict.startsWith("IAE:") && verdict.contains(op)
        && verdict.contains("arity"),
        "regression arity-refusal " + op, "saw " + verdict);
  }

  static void negativeOversized(String op, int args, int results) {
    Primops.Emitter e = mutvarEmitter(op);
    String verdict;
    try {
      ClassDesc cd = ClassDesc.of("w189.StubBig");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(args + 1), slots(results));
            cb.return_();
          }));
      verdict = "no-throw";
    } catch (IllegalArgumentException expected) {
      verdict = "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check(verdict.startsWith("IAE:") && verdict.contains(op),
        "negative oversized " + op, "saw " + verdict);
  }

  static void negativeEmpty(String op, int args, int results) {
    if (args == 0 && results == 0) {
      return;
    }
    Primops.Emitter e = mutvarEmitter(op);
    String verdict;
    try {
      ClassDesc cd = ClassDesc.of("w189.StubEmpty");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(0), slots(0));
            cb.return_();
          }));
      verdict = "no-throw";
    } catch (IllegalArgumentException expected) {
      verdict = "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check(verdict.startsWith("IAE:") && verdict.contains(op),
        "negative empty " + op, "saw " + verdict);
  }

  static void positiveEmit(String op, int args, int results) {
    Primops.Emitter e = mutvarEmitter(op);
    String verdict;
    try {
      ClassDesc cd = ClassDesc.of("w189.StubOk");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(args), slots(results));
            cb.return_();
          }));
      verdict = "emitted";
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check("emitted".equals(verdict), "positive emit " + op, "saw " + verdict);
  }

  static void refusingEmitters() {
    for (String name : new String[] {"fetchNandWordAddr#", "fetchNandIntArray#"}) {
      String verdict;
      try {
        new NandFamily().emitters().get(name).emit(null, new int[0], new int[0]);
        verdict = "no-throw";
      } catch (IllegalStateException expected) {
        verdict = "ISE:" + expected.getMessage();
      } catch (Throwable t) {
        verdict = t.getClass().getName() + ":" + t.getMessage();
      }
      check(verdict.contains("must be emitted by Codegen") && verdict.contains(name),
          "regression refusing " + name, "saw " + verdict);
    }
    String verdict;
    try {
      new TagToEnumFamily().emitters().get("tagToEnum#").emit(null, new int[0], new int[0]);
      verdict = "no-throw";
    } catch (IllegalStateException expected) {
      verdict = "ISE:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check(verdict.contains("must be emitted by Codegen"),
        "regression refusing tagToEnum#", "saw " + verdict);
  }

  static void positiveMutVarRts() {
    MutVar mv = new MutVar("a");
    check("a".equals(mv.read()), "positive mutvar read initial", String.valueOf(mv.read()));
    mv.write("b");
    check("b".equals(mv.read()), "positive mutvar write/read", String.valueOf(mv.read()));
    // GHC casMutVar# polarity: 0# = swapped, 1# = no swap; result is final cell value.
    Object prev = mv.compareAndExchange("b", "c");
    check("b".equals(prev) && "c".equals(mv.read()), "positive cas success witness+value",
        prev + "/" + mv.read());
    Object witness = mv.compareAndExchange("zzz", "d");
    check("c".equals(witness) && "c".equals(mv.read()), "positive cas failure witness+value",
        witness + "/" + mv.read());
    Object old = mv.getAndSet("e");
    check("c".equals(old) && "e".equals(mv.read()), "positive swap old+value",
        old + "/" + mv.read());
    Object fn = new Object();
    Object[] pair = MutVar.modify2(mv, fn);
    check(pair.length == 2 && "e".equals(pair[0]) && pair[1] instanceof Thunk
        && mv.read() instanceof Thunk, "positive modify2 old+z",
        pair[0] + "/" + pair[1] + "/" + mv.read());
    MutVar mv2 = new MutVar("x");
    Object[] pair2 = MutVar.modify(mv2, fn);
    check(pair2.length == 2 && "x".equals(pair2[0]) && pair2[1] instanceof Thunk
        && mv2.read() instanceof Thunk, "positive modify old+z",
        pair2[0] + "/" + pair2[1] + "/" + mv2.read());
  }

  static void positiveNandSteps() {
    ByteArray ba = ByteArrayOps.newByteArray(16);
    ByteArrayOps.atomicWriteWord(ba, 0, 0b1100L);
    long old = 0b1100L;
    long operand = 0b1010L;
    long witnessed = AtomicNandOps.array(ba, 0, operand, old);
    long want = ~(old & operand);
    check(witnessed == old && ByteArrayOps.atomicReadWord(ba, 0) == want,
        "positive nand array witness+value", witnessed + "/" + ByteArrayOps.atomicReadWord(ba, 0));
    long live = ByteArrayOps.atomicReadWord(ba, 0);
    long raced = AtomicNandOps.array(ba, 0, 0b1111L, 0x1234L);
    check(raced == live && ByteArrayOps.atomicReadWord(ba, 0) == live,
        "positive nand array lost-race witness", raced + "/" + live);
  }

  static void negativeNandRefusals() {
    String verdict;
    try {
      AtomicNandOps.addr(null, 1L, 2L);
      verdict = "no-throw";
    } catch (IllegalStateException expected) {
      verdict = "ISE:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check(verdict.contains("REFUSED: fetchNandWordAddr# on null Addr"),
        "negative nand addr null carrier", "saw " + verdict);
    ByteArray ba = ByteArrayOps.newByteArray(16);
    try {
      AtomicNandOps.array(ba, 2, 1L, 0L);
      verdict = "no-throw";
    } catch (IndexOutOfBoundsException expected) {
      verdict = "IOOBE:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check(verdict.startsWith("IOOBE:"), "negative nand array past-end index",
        "saw " + verdict);
    try {
      AtomicNandOps.array(ba, -1, 1L, 0L);
      verdict = "no-throw";
    } catch (IndexOutOfBoundsException expected) {
      verdict = "IOOBE:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check(verdict.startsWith("IOOBE:"), "negative nand array negative index",
        "saw " + verdict);
  }

  // --- TagToEnum / NAND handler scaffolding (CompilerFamiliesAuditCheck shape). ---

  static Ident ident(int i) {
    String name = "w189t" + i;
    return new Ident(name, "value", null, null, "var", name, null, i);
  }

  static OpE tagOp(String name, int argc, List<Rep> results) {
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argc; i++) {
      args.add(new VarArg(ident(i)));
    }
    return new OpE(new Op("primop", name, null, null, null, null, null), args, results, null);
  }

  static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("w189-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  static Codegen.Method wordMethod(Codegen cg, int argc) {
    Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
    for (int i = 0; i < argc; i++) {
      m.locals.put(ident(i).key(), new Codegen.Local(16 + i, false));
    }
    m.next = 64;
    return m;
  }

  static String lowerTag(OpE op, int argc) {
    try {
      Codegen cg = codegen("TagShape");
      Handler handler = new TagToEnumFamily().handlers().get("tagToEnum#");
      handler.lower(op, new Codegen.Tail(), wordMethod(cg, argc), context(cg));
      return "no-throw";
    } catch (Codegen.Failure expected) {
      return "Failure:" + expected.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  static void tagHandlerGates() {
    String arity0 = lowerTag(tagOp("tagToEnum#", 0, List.of()), 0);
    check(arity0.contains("single Int# argument"), "regression tagtoenum arity 0",
        "saw " + arity0);
    String arity2 = lowerTag(tagOp("tagToEnum#", 2, List.of()), 2);
    check(arity2.contains("single Int# argument"), "regression tagtoenum arity 2",
        "saw " + arity2);
    String wrongName = lowerTag(tagOp("bogus#", 1, List.of(Rep.LIFTED)), 1);
    check(wrongName.contains("single Int# argument"), "regression tagtoenum wrong name",
        "saw " + wrongName);
    String wrongResult = lowerTag(tagOp("tagToEnum#", 1, List.of(Rep.INT)), 1);
    check(wrongResult.contains("refuses non-lifted result"),
        "regression tagtoenum non-lifted result", "saw " + wrongResult);
    // Exact-arity, lifted-lane calls sail past the family gate into Codegen,
    // which then owns the missing-tycon refusal (proves pass-through).
    String passthrough = lowerTag(tagOp("tagToEnum#", 1, List.of(Rep.LIFTED)), 1);
    check(passthrough.contains("without result_tycon"), "positive tagtoenum gate pass-through",
        "saw " + passthrough);
  }

  static void nandHandlerGates() throws Exception {
    Codegen cg = codegen("NandShape");
    CodegenCtx ctx = context(cg);
    for (boolean array : List.of(false, true)) {
      String name = array ? "fetchNandIntArray#" : "fetchNandWordAddr#";
      Handler handler = new NandFamily().handlers().get(name);
      List<Arg> good = array
          ? List.of(new VarArg(ident(0)), new VarArg(ident(1)),
              new VarArg(ident(2)), new VarArg(ident(3)))
          : List.of(new VarArg(ident(0)), new VarArg(ident(1)), new VarArg(ident(2)));
      List<Rep> results = array ? List.of(Rep.INT) : List.of(Rep.WORD);
      String verdict;
      try {
        OpE shortOp = new OpE(new Op("primop", name, null, null, null, null, null),
            good.subList(0, good.size() - 1), results, null);
        handler.lower(shortOp, new Codegen.Tail(), wordMethod(cg, good.size() - 1), ctx);
        verdict = "no-throw";
      } catch (Codegen.Failure expected) {
        verdict = "Failure:" + expected.getMessage();
      }
      check(verdict.contains("invalid argument or result shape"),
          "negative nand short-args " + name, "saw " + verdict);
      try {
        OpE wrongOp = new OpE(new Op("primop", name, null, null, null, null, null),
            good, List.of(Rep.VOID), null);
        handler.lower(wrongOp, new Codegen.Tail(), wordMethod(cg, good.size()), ctx);
        verdict = "no-throw";
      } catch (Codegen.Failure expected) {
        verdict = "Failure:" + expected.getMessage();
      }
      check(verdict.contains("invalid argument or result shape"),
          "negative nand wrong-results " + name, "saw " + verdict);
    }
  }

  public static void main(String[] args) throws Exception {
    for (Map.Entry<String, int[]> row : Map.of(
        "newMutVar#", new int[] {1, 1},
        "readMutVar#", new int[] {1, 1},
        "writeMutVar#", new int[] {2, 0},
        "casMutVar#", new int[] {3, 2},
        "reallyUnsafePtrEquality#", new int[] {2, 1},
        "atomicSwapMutVar#", new int[] {2, 1},
        "atomicModifyMutVar2#", new int[] {2, 2},
        "atomicModifyMutVar_#", new int[] {2, 2}).entrySet()) {
      regressionArity(row.getKey(), row.getValue()[0], row.getValue()[1]);
    }
    for (Map.Entry<String, int[]> row : Map.of(
        "newMutVar#", new int[] {1, 1},
        "readMutVar#", new int[] {1, 1},
        "writeMutVar#", new int[] {2, 0},
        "casMutVar#", new int[] {3, 2},
        "reallyUnsafePtrEquality#", new int[] {2, 1},
        "atomicSwapMutVar#", new int[] {2, 1},
        "atomicModifyMutVar2#", new int[] {2, 2},
        "atomicModifyMutVar_#", new int[] {2, 2}).entrySet()) {
      positiveEmit(row.getKey(), row.getValue()[0], row.getValue()[1]);
      negativeOversized(row.getKey(), row.getValue()[0], row.getValue()[1]);
      negativeEmpty(row.getKey(), row.getValue()[0], row.getValue()[1]);
    }
    refusingEmitters();
    positiveMutVarRts();
    positiveNandSteps();
    negativeNandRefusals();
    tagHandlerGates();
    nandHandlerGates();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    # Nix-store fallback (same layout the repo pins via nix develop).
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build rts+compiler, compile the scratch probe, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    java = _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    # Rebuild through the repo fast path so the probe exercises the fix.
    proc = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w189-mutvar-tag-"))
    (tmp / "W189MutVarTagProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W189MutVarTagProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "ghcjvm.compiler.W189MutVarTagProbe"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _HARNESS_OUT["out"] = out
    return out


def _run_check(cls: str) -> str:
    """Run one repo compiler check; the triad never weakens its assertions."""
    java = _java()
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test",
                            "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


class MutVarTagFamilyFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every mutvar row is arity-guarded; refusal builders stay outlined."""
        family = MUTVAR_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", family)
        self.assertIn("checked(String op", family)
        for op, (want_args, want_results) in MUTVAR_ROWS.items():
            needle = 'checked("%s", %d, %d,' % (op, want_args, want_results)
            self.assertIn(needle, family, "unguarded row: " + op)
        # Cold builder keeps string assembly out of hot paths/checked
        # helpers: .concat chains, never + inside the refusal builder.
        m = re.search(r"private static IllegalArgumentException refuseArity"
                      r"\(.*?\{.*?\n  \}", family, re.DOTALL)
        self.assertIsNotNone(m, "refuseArity builder missing")
        self.assertNotIn(" + ", m.group(0).split("return ")[1])
        self.assertIn(".concat(", m.group(0))
        # The NAND sibling keeps its inventory and refusal contract.
        nand = NAND_FAMILY.read_text(encoding="utf-8")
        for op in ("fetchNandWordAddr#", "fetchNandIntArray#"):
            self.assertIn('"%s"' % op, nand, "sibling lost row: " + op)
        self.assertIn("must be emitted by Codegen", nand)
        self.assertIn("invalid argument or result shape", nand)
        self.assertIn(".concat(", nand)
        # The tagToEnum family gate pins name, arity, and the lifted lane.
        tag = TAGTOENUM_FAMILY.read_text(encoding="utf-8")
        self.assertIn('"tagToEnum#"', tag)
        self.assertIn("failTagToEnumArity", tag)
        self.assertIn("failTagToEnumResult", tag)
        self.assertIn("Rep.LIFTED", tag)
        self.assertIn("non-lifted result", tag)


class MutVarTagRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_arity(self) -> None:
        """Regression: truncated slots fail closed naming the op and arity."""
        out = _harness_out()
        for op in MUTVAR_ROWS:
            self.assertIn("ok w189-mutvar-tag: regression arity-refusal %s"
                          % op, out,
                          "regression leg failed for " + op + ":\n"
                          + out[-3000:])
        for name in ("fetchNandWordAddr#", "fetchNandIntArray#",
                     "tagToEnum#"):
            self.assertIn("ok w189-mutvar-tag: regression refusing %s" % name,
                          out, "refusing leg missing for " + name)
        for leg in ("regression tagtoenum arity 0",
                    "regression tagtoenum arity 2",
                    "regression tagtoenum wrong name",
                    "regression tagtoenum non-lifted result"):
            self.assertIn("ok w189-mutvar-tag: " + leg, out,
                          "regression leg missing: " + leg)
        self.assertIn("ALL OK", out)


class MutVarTagPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; valid edge programs run exactly."""
        out = _harness_out()
        for op in MUTVAR_ROWS:
            self.assertIn("ok w189-mutvar-tag: positive emit %s" % op, out,
                          "positive emit failed for " + op)
        for leg in ("positive mutvar read initial",
                    "positive mutvar write/read",
                    "positive cas success witness+value",
                    "positive cas failure witness+value",
                    "positive swap old+value",
                    "positive modify2 old+z",
                    "positive modify old+z",
                    "positive nand array witness+value",
                    "positive nand array lost-race witness",
                    "positive tagtoenum gate pass-through"):
            self.assertIn("ok w189-mutvar-tag: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo emit/run legs for the touched rows stay green.
        nand = _run_check("ghcjvm.compiler.NandEmitCheck")
        self.assertIn("checks passed", nand)
        mutvar = _run_check("ghcjvm.compiler.MutVarAtomicEmitCheck")
        self.assertIn("PASS", mutvar)
        audit = _run_check("ghcjvm.compiler.CompilerFamiliesAuditCheck")
        self.assertIn("families-audit-checks", audit)


class MutVarTagNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): oversized/empty slots and corrupt lanes refuse."""
        out = _harness_out()
        for op in MUTVAR_ROWS:
            self.assertIn("ok w189-mutvar-tag: negative oversized %s" % op,
                          out, "negative oversized missing for " + op)
            self.assertIn("ok w189-mutvar-tag: negative empty %s" % op,
                          out, "negative empty missing for " + op)
        for leg in ("negative nand addr null carrier",
                    "negative nand array past-end index",
                    "negative nand array negative index",
                    "negative nand short-args fetchNandWordAddr#",
                    "negative nand short-args fetchNandIntArray#",
                    "negative nand wrong-results fetchNandWordAddr#",
                    "negative nand wrong-results fetchNandIntArray#"):
            self.assertIn("ok w189-mutvar-tag: " + leg, out,
                          "negative leg missing: " + leg)


if __name__ == "__main__":
    unittest.main()
