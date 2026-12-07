# SPDX-License-Identifier: Apache-2.0
"""Pixel W192 JVM RTS/compiler continuation prompt edge-case triad.

Pixel ``continuation-prompt`` hardens ``ContinuationCapture``,
``ContinuationOps``, ``ContinueResume`` (RTS) and ``ContinuationFamily``
(compiler) for delimited-continuation ``prompt#``/``control0#`` edge cases
(INV-STACK-002: the Java stack is never load-bearing for Haskell
correctness, so every malformed delimiter, tag, or slice bound fails closed
on the explicit stack instead of crashing or silently miscompiling).

Upstream oracle (pinned GHC 9.14 ``testsuite/tests/rts/continuations``):
``cont_missing_prompt_err`` runs ``prompt tag1 $ control0 tag2 ...`` and
must die with exit 1 and the exact ``NoMatchingContinuationPrompt`` stderr.
Natively ``stg_control0zh_ll`` jumps to ``stg_raisezh`` when the capture
finds no prompt (see Note [When capturing the continuation fails] in
``rts/Continuation.c``): a catchable Haskell exception, not a fault. The
engine layer instead reports capture rejections as target FAULT guards
(exit 4, invisible to ``catch#``); the GHC raise conversion itself lives in
``PromptTagOps.control0`` (not an owned path here) and is covered by the
``test_pixel_w185_continuations_triad`` green legs, which this module does
not disturb.

Pre-fix defects (all in the four owned paths):

* ``ContinueResume.run`` ignored its stage label, so a corrupt non-zero
  label silently returned ``RETURN`` into the caller's frame instead of
  failing closed.
* ``ContinuationOps.control0`` admitted the handler before the tag, so a
  call with both a null prompt tag and an inapplicable handler reported
  the handler fault instead of the tag fault (opposite order from
  ``PromptTagOps.prompt``, which checks the tag first).
* ``ContinuationCapture`` let an unbounded ``totalR`` reach the detach
  commit, where ``refs + 2`` (slice plus the prompt's two ref slots) is a
  single int addition that could wrap negative; the flat-slice mask offset
  was never range-checked against the copied slice; and the flat restore
  path trusted its lanes (null slices or a mask offset past the word lane
  escaped as ``NullPointer``/``IllegalStateException`` instead of FAULT).
* ``ContinuationFamily.emitControl`` dereferenced a null ``op``/``args``
  lane into a raw ``NullPointerException`` instead of the arity refusal,
  and emitted ``aload`` for tag/handler slots without checking they name
  allocated method locals (a negative or past-the-frame slot corrupts the
  classfile far from the offending ``control0#`` site).

Fix (owned paths only): label refusal in ``ContinueResume``; tag-first
fail-closed ordering in ``ContinuationOps.control0``; the ``refs + 2``
capture margin, the mask-offset range gate, and the restore bounds
pre-check in ``ContinuationCapture``; null-lane arity guards plus the
allocated-slot gate (new ``failControlSlot`` cold arm) in
``ContinuationFamily``. No valid input changes behavior; the emission
target stays ``PromptTagOps.control0`` with the unchanged descriptor.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (original ``run`` body, handler-first
  order, original arity condition without the slot gate) fails its fix
  predicate, and the pre-fix overlays go red at runtime (bad label
  returns ``RETURN``, null tag reports the handler fault, null args and
  out-of-frame slots escape ``lower`` without a refusal) while the fixed
  tree is green.
* positive (+): valid round-trips still work end to end (same-tag capture
  through ``Dispatcher`` with the handler observing the ``Pap``,
  ``ContinueResume`` label 0 returning, empty-capture restore staging,
  and a valid tail ``control0#`` lowering that verifies and emits exactly
  one ``PromptTagOps.control0`` call).
* negative (-): corrupt/contract-violating inputs fail closed
  deterministically with no raise and no crash: missing prompts (empty
  stack, wrong tag) and dangling word payloads keep their exact engine
  fault compositions with the stack preserved, null tags/captures,
  drifted detach bounds, bad labels, null op/args lanes, and
  out-of-frame slots all refuse loudly at their own site.

Portability: both drivers are pure-Java probes compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux
(``sys.platform.startswith('linux')`` needs no branch here).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CAPTURE_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/ContinuationCapture.java"
OPS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/ContinuationOps.java"
RESUME_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/ContinueResume.java"
FAMILY_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler/ContinuationFamily.java"

ENGINE_BAD_TAG = "control0 capture rejected: invalid tag or masking state"
ENGINE_BAD_HANDLER = "control0 requires an applicable handler"
ENGINE_BARRIER = "control0 capture rejected: capture barrier before matching prompt"
ENGINE_DANGLING = "control0 capture rejected: dangling stack word payload"
ENGINE_NULL_CAPTURE = "continuation requires a capture and applicable action"
RESUME_BAD_LABEL = "continue-resume invalid stage label 3"
FAMILY_ARITY = "control0# expects three logical arguments"
FAMILY_SLOT = "control0# expects allocated tag and handler slots"


def _java_home() -> Path | None:
    env = os.environ.get("JAVA_HOME")
    if env:
        home = Path(env)
        if (home / "bin" / "java").is_file():
            return home
    which = shutil.which("java")
    if which:
        return Path(which).resolve().parents[1]
    return None


def _javac() -> Path | None:
    env = os.environ.get("JAVA_HOME")
    if env and (Path(env) / "bin" / "javac").is_file():
        return Path(env) / "bin" / "javac"
    which = shutil.which("javac")
    return Path(which) if which else None


def _build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        candidate = Path(raw)
        return candidate if candidate.is_absolute() else ROOT / candidate
    return ROOT / ".build"


BUILD_ROOT = _build_root()
RTS = BUILD_ROOT / "jvm" / "rts"
COMPILER = BUILD_ROOT / "jvm" / "compiler"

RTS_DRIVER_MAIN = "ghcjvm.rts.W192ContinuationDriver"
COMPILER_DRIVER_MAIN = "ghcjvm.compiler.W192ContinuationEmitDriver"

RTS_DRIVER_SRC = r"""
package ghcjvm.rts;

public final class W192ContinuationDriver {
  private W192ContinuationDriver() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static final class Handler extends Code {
    final Object result = new Object();
    final Info entry =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w192-handler", 0, 1, 2, 0, 0);
    Object seen;
    @Override public int run(int label, Fiber f) {
      seen = f.r[0];
      f.clearResultBank();
      f.r[0] = result;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  private static final class Ret extends Code {
    final Info entry =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w192-ret", 0, 0, 1, 0, 0);
    int calls;
    @Override public int run(int label, Fiber f) {
      calls++;
      f.r[0] = "w192-value";
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  private static final class Noop extends Code {
    final Info entry =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w192-noop", 0, 0, 1, 0, 0);
    @Override public int run(int label, Fiber f) { return Abi.RETURN; }
    @Override public Info info(int label) { return entry; }
  }

  public static void main(String[] args) {
    Handler handler = new Handler();

    // Null tag with an inapplicable handler: the tag fault wins (tag-first
    // order, mirroring PromptTagOps.prompt). Pre-fix this reported the
    // handler fault.
    Fiber both = fiber(128);
    int brc = ContinuationOps.control0(both, null, new Object());
    check("w192.null-tag-first",
        brc == Abi.FAULT && both.raised == null
            && "control0 capture rejected: invalid tag or masking state"
                .equals(both.faultMessage()),
        "status=" + brc + " fault=" + both.faultMessage());

    // Null tag with an applicable handler: same tag fault, no raise.
    Fiber ntag = fiber(128);
    int nrc = ContinuationOps.control0(ntag, null, handler.entry);
    check("w192.null-tag-valid-handler",
        nrc == Abi.FAULT && ntag.raised == null
            && "control0 capture rejected: invalid tag or masking state"
                .equals(ntag.faultMessage()),
        "status=" + nrc + " fault=" + ntag.faultMessage());

    // Missing prompt (STOP bottom): engine-level barrier fault, no raise,
    // stack preserved.
    Fiber missing = fiber(128);
    int refsBefore = missing.stackDepthRefs();
    int wordsBefore = missing.stackDepthWords();
    int mrc = ContinuationOps.control0(missing, PromptTag.fresh(), handler.entry);
    check("w192.missing-prompt-engine",
        mrc == Abi.FAULT && missing.raised == null
            && "control0 capture rejected: capture barrier before matching prompt"
                .equals(missing.faultMessage())
            && missing.stackDepthRefs() == refsBefore
            && missing.stackDepthWords() == wordsBefore,
        "status=" + mrc + " fault=" + missing.faultMessage());

    // Wrong tag: identity equality never matches; the scan passes the
    // foreign prompt and stops at the STOP barrier. Fault, no raise,
    // stack preserved.
    Fiber scoped = fiber(128);
    Ret body = new Ret();
    PromptTag t1 = PromptTag.fresh();
    check("w192.prompt-installs",
        PromptTagOps.prompt(scoped, t1, body.entry) == 0, "prompt install failed");
    int sRefs = scoped.stackDepthRefs();
    int sWords = scoped.stackDepthWords();
    int wrc = ContinuationOps.control0(scoped, PromptTag.fresh(), handler.entry);
    check("w192.wrong-tag-engine",
        wrc == Abi.FAULT && scoped.raised == null
            && "control0 capture rejected: capture barrier before matching prompt"
                .equals(scoped.faultMessage())
            && scoped.stackDepthRefs() == sRefs && scoped.stackDepthWords() == sWords,
        "status=" + wrc + " fault=" + scoped.faultMessage());

    // Dangling word payload fails closed with its exact composition.
    Fiber dangling = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    if (!dangling.reserve(1, 0)) {
      throw new AssertionError("dangling reserve");
    }
    dangling.pushW(77L);
    int drc = ContinuationOps.control0(dangling, PromptTag.fresh(), handler.entry);
    check("w192.dangling-engine",
        drc == Abi.FAULT && dangling.raised == null
            && "control0 capture rejected: dangling stack word payload"
                .equals(dangling.faultMessage()),
        "status=" + drc + " fault=" + dangling.faultMessage());

    // Inapplicable handler keeps its exact refusal (valid tag).
    Fiber bad = fiber(128);
    int bhrc = ContinuationOps.control0(bad, PromptTag.fresh(), new Object());
    check("w192.bad-handler-engine",
        bhrc == Abi.FAULT && bad.raised == null
            && "control0 requires an applicable handler".equals(bad.faultMessage()),
        "status=" + bhrc + " fault=" + bad.faultMessage());

    // Null capture / null action resume refuses without touching the stack.
    Fiber ncap = fiber(128);
    int ncrc = ContinuationOps.resume(ncap, null, null);
    check("w192.null-capture-resume",
        ncrc == Abi.FAULT && ncap.raised == null
            && "continuation requires a capture and applicable action"
                .equals(ncap.faultMessage()),
        "status=" + ncrc + " fault=" + ncap.faultMessage());

    // Corrupt ContinueResume stage fails closed; label 0 still returns.
    Fiber resumeFiber = fiber(128);
    Info resumeFrame = ContinueResume.frame();
    int badLabel = resumeFrame.code.run(3, resumeFiber);
    check("w192.resume-bad-label",
        badLabel == Abi.FAULT
            && "continue-resume invalid stage label 3".equals(resumeFiber.faultMessage()),
        "status=" + badLabel + " fault=" + resumeFiber.faultMessage());
    Fiber goodFiber = fiber(128);
    int goodLabel = ContinueResume.frame().code.run(0, goodFiber);
    check("w192.resume-good-label",
        goodLabel == Abi.RETURN && goodFiber.faultMessage() == null,
        "status=" + goodLabel + " fault=" + goodFiber.faultMessage());

    // Same-tag capture round-trips through the Dispatcher.
    Fiber ok = fiber(4096);
    Ret okBody = new Ret();
    PromptTag t = PromptTag.fresh();
    PromptTagOps.prompt(ok, t, okBody.entry);
    Handler hh = new Handler();
    int orc = ContinuationOps.control0(ok, t, hh.entry);
    check("w192.roundtrip-captures",
        orc == Abi.CONTINUE && ok.faultMessage() == null && ok.raised == null,
        "status=" + orc + " fault=" + ok.faultMessage());
    int drain = Dispatcher.run(ok);
    check("w192.handler-gets-pap",
        drain == Abi.DONE && hh.seen instanceof Pap && ok.r[0] == hh.result
            && okBody.calls == 0,
        "drain=" + drain + " seen=" + hh.seen);

    // A drifted stack between prepare and detach fails closed instead of
    // detaching the wrong extent (negative/oob slice bound).
    Fiber drifting = fiber(128);
    PromptTag dt = PromptTag.fresh();
    if (!drifting.reserve(0, 2)) {
      throw new AssertionError("drift reserve");
    }
    drifting.pushR(dt);
    drifting.pushInfo(PromptFrame.frame());
    ContinuationCapture prepared;
    try {
      prepared = ContinuationCapture.prepare(drifting, dt);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError("prepare rejected a valid prompt", rejected);
    }
    PromptTag driftTag = PromptTag.fresh();
    if (!drifting.reserve(0, 2)) {
      throw new AssertionError("drift reserve 2");
    }
    drifting.pushR(driftTag);
    drifting.pushInfo(PromptFrame.frame());
    boolean drifted = false;
    try {
      prepared.detach(drifting);
    } catch (IllegalStateException expected) {
      drifted = expected.getMessage() != null
          && expected.getMessage().contains("owner changed stack after prepare");
    }
    check("w192.detach-drift-refused", drifted, "drifted detach did not refuse");

    // An empty capture restores on a fresh fiber (exercises the flat
    // restore bounds pre-check on the valid path).
    Fiber src = fiber(128);
    PromptTag et = PromptTag.fresh();
    if (!src.reserve(0, 2)) {
      throw new AssertionError("empty reserve");
    }
    src.pushR(et);
    src.pushInfo(PromptFrame.frame());
    ContinuationCapture empty;
    try {
      empty = ContinuationCapture.prepare(src, et);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError("prepare rejected an empty prompt", rejected);
    }
    empty.detach(src);
    Fiber dst = fiber(128);
    Noop noop = new Noop();
    int erc = ContinuationOps.resume(dst, empty, noop.entry);
    check("w192.resume-empty-capture",
        erc == Abi.CONTINUE && dst.faultMessage() == null
            && Dispatcher.run(dst) == Abi.DONE,
        "status=" + erc + " fault=" + dst.faultMessage());

    if (failures != 0) {
      System.out.println("w192-rts-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w192-rts-driver PASS");
  }
}
"""

COMPILER_DRIVER_SRC = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

public final class W192ContinuationEmitDriver {
  private W192ContinuationEmitDriver() {}

  private static final ContinuationFamily FAMILY = new ContinuationFamily();
  private static final Handler HANDLER = FAMILY.handlers().get("control0#");
  private static final Ident TAG = ident("tag");
  private static final Ident HANDLER_ARG = ident("handler");
  private static final Ident STATE = ident("state");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_WORDS = ConstantDescs.CD_long.arrayType();
  private static final List<Rep> VOID = List.of();

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static OpE operation(List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", "control0#", null, null, null, null, null),
        args, results, null);
  }

  private static OpE operation(List<Rep> results) {
    return new OpE(new Op("primop", "control0#", null, null, null, null, null),
        List.of(new VarArg(TAG), new VarArg(HANDLER_ARG), new VarArg(STATE)), results, null);
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("w192-test", name, List.of(), List.of(), Map.of(), Map.of(),
        Map.of(), new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, CodeBuilder cb) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(TAG.key(), new Codegen.Local(4, true));
    m.locals.put(HANDLER_ARG.key(), new Codegen.Local(6, true));
    // State# is a zero-width local (stateMode 0 in the reference harness).
    m.zeroWidth.add(STATE.key());
    m.next = 14;
    return m;
  }

  private static void expectFailure(String leg, OpE op, Codegen.Method m,
      Codegen.Cont k, CodegenCtx ctx, String fragment) {
    try {
      HANDLER.lower(op, k, m, ctx);
    } catch (Codegen.Failure expected) {
      check(leg, expected.getMessage() != null && expected.getMessage().contains(fragment),
          "wrong refusal: " + expected.getMessage());
      return;
    } catch (Throwable fatal) {
      check(leg, false, "escaped as " + fatal);
      return;
    }
    check(leg, false, "invalid control0# input accepted");
  }

  private static List<Arg> argsWithNull(int index) {
    List<Arg> args = new ArrayList<>(
        List.of(new VarArg(TAG), new VarArg(HANDLER_ARG), new VarArg(STATE)));
    args.set(index, null);
    return args;
  }

  private static void loadRef(CodeBuilder cb, int register, int local) {
    cb.aload(1); cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.ldc(register); cb.aaload(); cb.astore(local);
  }

  private static void validTailEmit() throws Exception {
    String module = "W192Continuation";
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Method newBlock =
        Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    newBlock.setAccessible(true);
    Codegen.BlockSpec entry = (Codegen.BlockSpec) newBlock.invoke(cg, Abi.FUNCTION, "local " + module);
    entry.wordArgs = 1;
    entry.refArgs = 3;
    entry.formalArity = 5;
    entry.body = cb -> {
      loadRef(cb, 0, 4); loadRef(cb, 1, 6); loadRef(cb, 2, 9);
      cb.aload(1); cb.getfield(CD_FIBER, "w", CD_WORDS);
      cb.iconst_0(); cb.laload(); cb.lstore(10);
      try {
        HANDLER.lower(operation(VOID), new Codegen.Tail(),
            method(cg, cb), ctx);
      } catch (Codegen.Failure failure) { throw new IllegalStateException(failure); }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.ofInternalName(Codegen.classNameOf("w192-test", module)), clb -> {
          try { build.invoke(cg, clb); }
          catch (IllegalAccessException | InvocationTargetException failed) {
            throw new IllegalStateException(failed);
          }
        });
    ProbeLoader loader = new ProbeLoader();
    loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check("w192.cemit-valid-tail-emits", errors.isEmpty(), "verify: " + errors);
    List<InvokeInstruction> calls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast)
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/PromptTagOps"))
        .filter(call -> call.method().name().stringValue().equals("control0"))
        .toList();
    check("w192.cemit-targets-raising-entry", calls.size() == 1
        && calls.getFirst().opcode() == Opcode.INVOKESTATIC
        && calls.getFirst().method().type().stringValue()
            .equals("(Lghcjvm/rts/Fiber;Lghcjvm/rts/PromptTag;Ljava/lang/Object;)I"),
        "calls=" + calls.size());
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() { super(W192ContinuationEmitDriver.class.getClassLoader()); }
    Class<?> define(byte[] bytes) { return defineClass(null, bytes, 0, bytes.length); }
  }

  public static void main(String[] args) throws Exception {
    Codegen cg = codegen("Guards");
    CodegenCtx ctx = context(cg);

    // Null lanes fail closed with the arity refusal, not an NPE.
    List<Arg> base = operation(VOID).args();
    expectFailure("w192.cemit-null-arg",
        operation(argsWithNull(0), VOID), method(cg, null), new Codegen.Tail(), ctx,
        "three logical arguments");
    expectFailure("w192.cemit-null-op",
        null, method(cg, null), new Codegen.Tail(), ctx, "three logical arguments");

    // Out-of-frame slots fail closed with the slot refusal, not a corrupt
    // classfile. Pre-fix these escaped lowering without any refusal.
    Codegen.Method oob = method(cg, null);
    oob.locals.put(TAG.key(), new Codegen.Local(50, true));
    expectFailure("w192.cemit-oob-slot",
        operation(VOID), oob, new Codegen.Tail(), ctx, "allocated tag and handler slots");
    Codegen.Method neg = method(cg, null);
    neg.locals.put(HANDLER_ARG.key(), new Codegen.Local(-1, true));
    expectFailure("w192.cemit-neg-slot",
        operation(VOID), neg, new Codegen.Tail(), ctx, "allocated tag and handler slots");

    // Existing arity behavior is unchanged.
    expectFailure("w192.cemit-bad-arity-still-refused",
        operation(base.subList(0, 2), VOID), method(cg, null), new Codegen.Tail(), ctx,
        "three logical arguments");

    // A valid tail site still lowers, verifies, and targets the raising entry.
    try {
      validTailEmit();
    } catch (Exception fatal) {
      check("w192.cemit-valid-tail-emits", false, "threw " + fatal);
    }

    if (failures != 0) {
      System.out.println("w192-compiler-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w192-compiler-driver PASS");
  }
}
"""


# Exact fixed spans excised for the pre-fix replays. Each replay must still
# compile; only the fail-closed behavior is removed.
FIXED_RESUME_SPAN = """\
  @Override
  public int run(int label, Fiber f) {
    if (label != 0) {
      return failBadLabel(f, label);
    }
"""

PREFIX_RESUME_SPAN = """\
  @Override
  public int run(int label, Fiber f) {
"""

FIXED_OPS_TAG_SPAN = """\
    // Null tags fail closed before handler admission, mirroring the
    // PromptTagOps.prompt order (tag, then action). The fault text repeats
    // ContinuationCapture.prepare's contract verbatim; the triad pins both
    // so the two compositions can never drift apart silently.
    if (tag == null) {
      return f.fault("control0 capture rejected: invalid tag or masking state");
    }
    if (!applicable(handler)) {
"""

PREFIX_OPS_TAG_SPAN = """\
    if (!applicable(handler)) {
"""

FIXED_FAMILY_ARITY_SPAN = """\
    if (op == null || op.op() == null || op.args() == null || op.resultReps() == null
        || !"primop".equals(op.op().k()) || !"control0#".equals(op.op().name())
        || op.args().size() != 3
        || op.args().get(0) == null || op.args().get(1) == null || op.args().get(2) == null) {
"""

PREFIX_FAMILY_ARITY_SPAN = """\
    if (!op.op().k().equals("primop") || !op.op().name().equals("control0#")
        || op.args().size() != 3) {
"""

FIXED_FAMILY_SLOT_SPAN = """\
    // The two aload slots below must name allocated method locals: a
    // negative or past-the-frame slot would otherwise emit a corrupt
    // classfile (or a verifier refusal far from this site) instead of a
    // fail-closed Codegen.Failure at the offending control0#.
    if (tag.local().slot() < 0 || handler.local().slot() < 0
        || tag.local().slot() >= m.next || handler.local().slot() >= m.next) {
      throw failControlSlot();
    }
"""

FIXED_CAPTURE_MARGIN_SPAN = "totalR > (long) Integer.MAX_VALUE - 2"
PREFIX_CAPTURE_MARGIN_SPAN = "totalR > Integer.MAX_VALUE"


def _fix_resume_predicate(source: str) -> bool:
    """True when the bad-label refusal is present."""
    return (
        "if (label != 0)" in source
        and "continue-resume invalid stage label" in source
        and "failBadLabel" in source
    )


def _fix_ops_predicate(source: str) -> bool:
    """True when the null-tag check precedes handler admission."""
    tag_at = source.find("if (tag == null)")
    handler_at = source.find("if (!applicable(handler))")
    return (
        tag_at >= 0
        and handler_at > tag_at
        and ENGINE_BAD_TAG in source
    )


def _fix_capture_predicate(source: str) -> bool:
    """True when all three slice-bounds hardenings are present."""
    return (
        source.count(FIXED_CAPTURE_MARGIN_SPAN) == 2
        and "captured mask offset outside slice" in source
        and "continuation slice has invalid restored bounds" in source
        and "finishFlatSlice(Fiber.StackView view" in source
        and "throws Rejected" in source
    )


def _fix_family_predicate(source: str) -> bool:
    """True when the null-lane arity and slot gates are present."""
    return (
        "op.args().get(0) == null" in source
        and "throw failControlSlot()" in source
        and "private static Codegen.Failure failControlSlot()" in source
        and "slot() >= m.next" in source
    )


def _pre_fix_resume(source: str) -> str:
    if FIXED_RESUME_SPAN not in source:
        raise AssertionError("resume span changed; update the synthesis replay")
    replay = source.replace(FIXED_RESUME_SPAN, PREFIX_RESUME_SPAN, 1)
    if _fix_resume_predicate(replay):
        raise AssertionError("resume synthesis replay still passes the predicate")
    return replay


def _pre_fix_ops(source: str) -> str:
    if FIXED_OPS_TAG_SPAN not in source:
        raise AssertionError("ops span changed; update the synthesis replay")
    replay = source.replace(FIXED_OPS_TAG_SPAN, PREFIX_OPS_TAG_SPAN, 1)
    if _fix_ops_predicate(replay):
        raise AssertionError("ops synthesis replay still passes the predicate")
    return replay


def _pre_fix_family(source: str) -> str:
    if FIXED_FAMILY_ARITY_SPAN not in source:
        raise AssertionError("family arity span changed; update the replay")
    if FIXED_FAMILY_SLOT_SPAN not in source:
        raise AssertionError("family slot span changed; update the replay")
    replay = source.replace(FIXED_FAMILY_ARITY_SPAN, PREFIX_FAMILY_ARITY_SPAN, 1)
    replay = replay.replace(FIXED_FAMILY_SLOT_SPAN, "", 1)
    if _fix_family_predicate(replay):
        raise AssertionError("family synthesis replay still passes the predicate")
    return replay


def _pre_fix_capture(source: str) -> str:
    if source.count(FIXED_CAPTURE_MARGIN_SPAN) != 2:
        raise AssertionError("capture margin spans changed; update the replay")
    replay = source.replace(FIXED_CAPTURE_MARGIN_SPAN, PREFIX_CAPTURE_MARGIN_SPAN)
    if "captured mask offset outside slice" not in replay:
        raise AssertionError("capture mask-offset span changed; update the replay")
    replay = replay.replace(
        "    // The outermost mask word must land inside the copied slice: a negative\n"
        "    // or past-the-end offset would make restore write outside the slice\n"
        "    // bounds (or throw out of restoreTopSlice), so fail closed here.\n"
        "    if (absOuterW >= 0\n"
        "        && ((long) absOuterW - (long) wStart < 0"
        " || (long) absOuterW - (long) wStart >= totalW)) {\n"
        '      throw new Rejected("captured mask offset outside slice");\n'
        "    }\n",
        "",
        1,
    )
    replay = replay.replace(
        "      // Fail closed before restoreTopSlice: a null lane or a mask offset at\n"
        "      // or past the word lane would otherwise escape as a NullPointer or\n"
        "      // IllegalStateException instead of a target FAULT guard.\n"
        "      if (flatWs == null || flatRs == null || flatCount < 0\n"
        "          || flatOuterOff >= flatWs.length) {\n"
        '        return f.fault("continuation slice has invalid restored bounds");\n'
        "      }\n",
        "",
        1,
    )
    if _fix_capture_predicate(replay):
        raise AssertionError("capture synthesis replay still passes the predicate")
    return replay


def _compile(tree: Path, sources: list[Path], classpath: str) -> None:
    javac = _javac()
    assert javac is not None
    out = tree / "classes"
    out.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [str(javac), "-Xlint:all", "-Werror", "-d", str(out),
         "-cp", classpath, *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)
    if proc.returncode != 0:
        raise AssertionError(
            "overlay javac failed:\n" + proc.stdout + proc.stderr)


def _run_java(classpath: str, main: str) -> subprocess.CompletedProcess:
    home = _java_home()
    assert home is not None
    return subprocess.run(
        [str(home / "bin" / "java"), "-Xmx1g", "-cp", classpath, main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300)


RTS_GREEN_LEGS = (
    "ok w192.null-tag-first",
    "ok w192.null-tag-valid-handler",
    "ok w192.missing-prompt-engine",
    "ok w192.prompt-installs",
    "ok w192.wrong-tag-engine",
    "ok w192.dangling-engine",
    "ok w192.bad-handler-engine",
    "ok w192.null-capture-resume",
    "ok w192.resume-bad-label",
    "ok w192.resume-good-label",
    "ok w192.roundtrip-captures",
    "ok w192.handler-gets-pap",
    "ok w192.detach-drift-refused",
    "ok w192.resume-empty-capture",
    "w192-rts-driver PASS",
)

COMPILER_GREEN_LEGS = (
    "ok w192.cemit-null-arg",
    "ok w192.cemit-null-op",
    "ok w192.cemit-oob-slot",
    "ok w192.cemit-neg-slot",
    "ok w192.cemit-bad-arity-still-refused",
    "ok w192.cemit-valid-tail-emits",
    "ok w192.cemit-targets-raising-entry",
    "w192-compiler-driver PASS",
)


class PixelW192ContinuationTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.capture = CAPTURE_SRC.read_text(encoding="utf-8")
        cls.ops = OPS_SRC.read_text(encoding="utf-8")
        cls.resume = RESUME_SRC.read_text(encoding="utf-8")
        cls.family = FAMILY_SRC.read_text(encoding="utf-8")
        cls.green_rts = None
        cls.green_compiler = None
        cls.red_rts = None
        cls.red_compiler = None
        home = _java_home()
        javac = _javac()
        if not (RTS.is_dir() and COMPILER.is_dir() and home is not None
                and javac is not None and (home / "bin" / "java").is_file()):
            return
        # Retained for the class lifetime; cleaned in tearDownClass.
        cls._tmp = tempfile.TemporaryDirectory(prefix="w192-cont-")
        work = Path(cls._tmp.name)
        rts_driver = work / "rtsdriver" / "ghcjvm" / "rts"
        rts_driver.mkdir(parents=True)
        rts_driver_file = (
            rts_driver / (RTS_DRIVER_MAIN.rsplit(".", 1)[-1] + ".java"))
        rts_driver_file.write_text(RTS_DRIVER_SRC, encoding="utf-8")
        _compile(work / "rtsdriver", [rts_driver_file], str(RTS))
        cls._rts_driver = str(work / "rtsdriver" / "classes")
        compiler_driver = work / "cdriver" / "ghcjvm" / "compiler"
        compiler_driver.mkdir(parents=True)
        compiler_driver_file = (
            compiler_driver / (COMPILER_DRIVER_MAIN.rsplit(".", 1)[-1] + ".java"))
        compiler_driver_file.write_text(COMPILER_DRIVER_SRC, encoding="utf-8")
        _compile(work / "cdriver", [compiler_driver_file],
                 str(COMPILER) + os.pathsep + str(RTS))
        cls._compiler_driver = str(work / "cdriver" / "classes")
        cls.green_rts = _run_java(
            cls._rts_driver + os.pathsep + str(RTS), RTS_DRIVER_MAIN)
        cls.green_compiler = _run_java(
            cls._compiler_driver + os.pathsep + str(COMPILER)
            + os.pathsep + str(RTS), COMPILER_DRIVER_MAIN)
        red_rts = work / "redrts" / "ghcjvm" / "rts"
        red_rts.mkdir(parents=True)
        (red_rts / "ContinueResume.java").write_text(
            _pre_fix_resume(cls.resume), encoding="utf-8")
        (red_rts / "ContinuationOps.java").write_text(
            _pre_fix_ops(cls.ops), encoding="utf-8")
        _compile(work / "redrts",
                 [red_rts / "ContinueResume.java",
                  red_rts / "ContinuationOps.java"], str(RTS))
        cls.red_rts = _run_java(
            str(work / "redrts" / "classes") + os.pathsep + cls._rts_driver
            + os.pathsep + str(RTS), RTS_DRIVER_MAIN)
        red_family = work / "redfam" / "ghcjvm" / "compiler"
        red_family.mkdir(parents=True)
        (red_family / "ContinuationFamily.java").write_text(
            _pre_fix_family(cls.family), encoding="utf-8")
        _compile(work / "redfam",
                 [red_family / "ContinuationFamily.java"],
                 str(COMPILER) + os.pathsep + str(RTS))
        cls.red_compiler = _run_java(
            str(work / "redfam" / "classes") + os.pathsep + cls._compiler_driver
            + os.pathsep + str(COMPILER) + os.pathsep + str(RTS),
            COMPILER_DRIVER_MAIN)

    @classmethod
    def tearDownClass(cls):
        tmp = getattr(cls, "_tmp", None)
        if tmp is not None:
            tmp.cleanup()

    def _need_runtime(self):
        if self.green_rts is None or self.green_compiler is None:
            self.skipTest(
                "runtime legs need the built RTS+compiler and a JDK "
                "(make rts-build-fast compiler-build-fast inside nix develop)")

    def test_regression_fix_predicates(self):
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for name, replay, predicate, fixed in (
            ("resume", _pre_fix_resume(self.resume),
             _fix_resume_predicate, self.resume),
            ("ops", _pre_fix_ops(self.ops),
             _fix_ops_predicate, self.ops),
            ("capture", _pre_fix_capture(self.capture),
             _fix_capture_predicate, self.capture),
            ("family", _pre_fix_family(self.family),
             _fix_family_predicate, self.family),
        ):
            with self.subTest(name=name):
                self.assertFalse(predicate(replay),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(predicate(fixed),
                                "predicate must pass on the fixed source")

    def test_regression_runtime_red_then_green(self):
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        self._need_runtime()
        assert self.red_rts is not None and self.red_compiler is not None
        assert self.green_rts is not None and self.green_compiler is not None
        self.assertNotEqual(
            self.red_rts.returncode, 0,
            "pre-fix RTS overlay must fail:\n"
            + self.red_rts.stdout + self.red_rts.stderr)
        self.assertIn("NOT OK w192.null-tag-first", self.red_rts.stdout)
        self.assertIn("NOT OK w192.resume-bad-label", self.red_rts.stdout)
        self.assertNotEqual(
            self.red_compiler.returncode, 0,
            "pre-fix compiler overlay must fail:\n"
            + self.red_compiler.stdout + self.red_compiler.stderr)
        self.assertIn("NOT OK w192.cemit-null-arg", self.red_compiler.stdout)
        self.assertIn("NOT OK w192.cemit-null-op", self.red_compiler.stdout)
        self.assertIn("NOT OK w192.cemit-oob-slot", self.red_compiler.stdout)
        self.assertEqual(
            self.green_rts.returncode, 0,
            "fixed RTS tree must pass:\n"
            + self.green_rts.stdout + self.green_rts.stderr)
        self.assertIn("w192-rts-driver PASS", self.green_rts.stdout)
        self.assertEqual(
            self.green_compiler.returncode, 0,
            "fixed compiler tree must pass:\n"
            + self.green_compiler.stdout + self.green_compiler.stderr)
        self.assertIn("w192-compiler-driver PASS", self.green_compiler.stdout)

    def test_positive_runtime_green(self):
        """Every valid round-trip and emission leg passes end to end."""
        self._need_runtime()
        assert self.green_rts is not None and self.green_compiler is not None
        self.assertEqual(self.green_rts.returncode, 0,
                         self.green_rts.stdout + self.green_rts.stderr)
        for leg in RTS_GREEN_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, self.green_rts.stdout)
        self.assertEqual(self.green_compiler.returncode, 0,
                         self.green_compiler.stdout + self.green_compiler.stderr)
        for leg in COMPILER_GREEN_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, self.green_compiler.stdout)

    def test_positive_emission_target_unchanged(self):
        """The family still emits the raising entry with its descriptor."""
        self.assertIn('ClassDesc.of("ghcjvm.rts.PromptTagOps")', self.family)
        self.assertIn(
            "MethodTypeDesc.of(CD_int, CD_FIBER, CD_TAG, CD_Object)",
            self.family)

    def test_negative_engine_faults_pinned(self):
        """Missing-prompt and contract faults keep their exact compositions."""
        self._need_runtime()
        assert self.green_rts is not None
        self.assertEqual(self.green_rts.returncode, 0,
                         self.green_rts.stdout + self.green_rts.stderr)
        for leg in ("ok w192.missing-prompt-engine",
                    "ok w192.wrong-tag-engine",
                    "ok w192.dangling-engine",
                    "ok w192.bad-handler-engine",
                    "ok w192.null-tag-valid-handler",
                    "ok w192.null-capture-resume",
                    "ok w192.detach-drift-refused"):
            with self.subTest(leg=leg):
                self.assertIn(leg, self.green_rts.stdout)
        # The tag-fault composition is a verbatim contract shared by the
        # engine entry and the capture classifier: pin both so neither can
        # drift without this leg going red.
        self.assertIn(ENGINE_BAD_TAG, self.ops)
        self.assertIn("invalid tag or masking state", self.capture)

    def test_negative_no_silent_refusal_weakening(self):
        """Refusals stay exact: no prefix matching, no swallowed NPEs."""
        self.assertNotIn("startsWith", self.ops)
        self.assertNotIn("catch (NullPointerException", self.family)
        self.assertNotIn("throws NullPointerException", self.family)
        owned = self.ops + self.capture + self.resume + self.family
        # Full compositions pinned verbatim in the owned sources.
        for text in (ENGINE_BAD_TAG, ENGINE_BAD_HANDLER, ENGINE_NULL_CAPTURE,
                     FAMILY_ARITY, FAMILY_SLOT):
            with self.subTest(text=text):
                self.assertIn(text, owned)
        # Engine compositions assembled at runtime (control0Rejected prefix
        # plus the Rejected suffix, failBadLabel plus the label): pin each
        # suffix in the owned sources and the full composition in the driver
        # whose runtime legs assert it end to end.
        for suffix in ("capture barrier before matching prompt",
                       "dangling stack word payload",
                       "continue-resume invalid stage label"):
            with self.subTest(suffix=suffix):
                self.assertIn(suffix, owned)
        for text in (ENGINE_BARRIER, ENGINE_DANGLING, RESUME_BAD_LABEL):
            with self.subTest(text=text):
                self.assertIn(text, RTS_DRIVER_SRC)


if __name__ == "__main__":
    unittest.main()

