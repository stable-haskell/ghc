// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_boolean;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code thread} family (Goal 0024 fork slice): {@code myThreadId#} and
 * {@code threadStatus#} over the ADR 0023 holder seam, the blocking {@code
 * killThread#} handler over {@link ghcjvm.rts.KillThreadOps}, and the label
 * rows {@code labelThread#}/{@code threadLabel#}/{@code
 * isCurrentThreadBound#} over {@link ghcjvm.rts.ThreadLabelOps}. {@code
 * Primops} keeps the {@code Spec} shapes. Claims: {@code
 * primops/families/thread.json}.
 */
public final class ThreadFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "thread";
  }

  private static final ClassDesc CD_THREADID = ClassDesc.of("ghcjvm.rts.ThreadId");
  private static final ClassDesc CD_THREADOPS = ClassDesc.of("ghcjvm.rts.ThreadOps");
  private static final ClassDesc CD_KILLTHREADOPS = ClassDesc.of("ghcjvm.rts.KillThreadOps");
  // Assembled via of(), not parsed: in a fresh JVM that loads this family
  // first, the ofDescriptor form threw during class init; the of() form
  // does not. No root-cause claim beyond that observation.
  private static final MethodTypeDesc MT_KILLTHREAD = MethodTypeDesc.of(
      java.lang.constant.ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber"),
      ClassDesc.of("java.lang.Object"), ClassDesc.of("java.lang.Object"));
  private static final MethodTypeDesc MT_CLEAR_BANK =
      MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_void);
  private static final MethodTypeDesc MT_FOR_FIBER = MethodTypeDesc.ofDescriptor(
      "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/ThreadId;");
  private static final MethodTypeDesc MT_STATUS = MethodTypeDesc.ofDescriptor(
      "(Lghcjvm/rts/ThreadId;)[I");
  private static final ClassDesc CD_THREADLABELOPS = ClassDesc.of("ghcjvm.rts.ThreadLabelOps");
  private static final ClassDesc CD_BYTEARRAY = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  // Assembled via of(), not parsed (the MT_KILLTHREAD precedent above).
  private static final MethodTypeDesc MT_SET_LABEL = MethodTypeDesc.of(
      java.lang.constant.ConstantDescs.CD_void, CD_THREADID, CD_BYTEARRAY);
  private static final MethodTypeDesc MT_LABEL = MethodTypeDesc.of(
      CD_BYTEARRAY, CD_THREADID);
  private static final MethodTypeDesc MT_IS_BOUND = MethodTypeDesc.of(
      java.lang.constant.ConstantDescs.CD_long, CD_FIBER);
  /**
   * B3 shared killThread registries: {@code handlers()}, {@code
   * codegenOwned()}, and {@code controlEffects()} each built a fresh
   * single-row immutable per call; one static each serves every call.
   */
  private static final Map<String, Handler> HANDLERS =
      Map.of("killThread#", ThreadFamily::emitKillThreadBlocking);
  private static final Set<String> OWNED_KILL = Set.of("killThread#");
  private static final Set<String> CONTROL_KILL = Set.of("killThread#");
  /**
   * B3 hoisted resume probe: the non-tail arm of the blocking handler below
   * rebuilt this descriptor on every emission; the call shape is frozen.
   */
  private static final MethodTypeDesc MT_CAN_RESUME =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER);
  /**
   * B3 hoisted empty delivery: the tail arm of the blocking handler below
   * rebuilt this empty result list on every emission; the shape is frozen
   * (killThread# results are all VOID).
   */
  private static final List<Codegen.Val> NO_VALS = List.of();

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /**
   * B3 cold arity-refusal builder shared by all thread lanes (ArrayFamily
   * parity). The {@code checked} guard keeps only the length tests plus
   * the throw on the hot path; the message assembly and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the C2 {@code FreqInlineSize} budget. Previously a
   * short slot array surfaced as the JVM's own bounds refusal (notably a
   * short {@code threadStatus#} result bank, which drops one of the three
   * unboxed status lanes) and a long one was silently accepted; valid
   * arities emit byte-identical bodies.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "thread ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      // Allow CompilerFamiliesAuditCheck.registries() and PerfCodegenWeakTagB3Check
      // (both pass cb == null) to reach the blocking stub's IllegalStateException
      // while guarding all real CodeBuilder lowers.
      if (cb == null && "killThread#".equals(op)) {
        body.emit(cb, a, r);
        return;
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }

  // Physical slot shapes (zero-width State#/VOID positions carry no
  // slot): myThreadId# (1, 2) -> (0, 1); threadStatus# (2, 4) -> (1, 3),
  // the three unboxed status lanes; killThread# (3, 1) -> (2, 0), still
  // refusing (the blocking handler owns emission); labelThread# (3, 1)
  // -> (2, 0); threadLabel# (2, 3) -> (1, 2); isCurrentThreadBound#
  // (1, 2) -> (0, 1).
  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // myThreadId#: State# RealWorld -> (# State# RealWorld, ThreadId# #)
    // (1, 2, [VOID], [VOID, UNLIFTED]). The state arg is zero-width (no
    // lane read); the running fiber is local slot 1 (getMaskingState#
    // precedent); ThreadId.forFiber is the H4 sole creation site + memo.
    // Bounded implementation choice vs ADR 0023 decision 3: the emitter
    // unconditionally invokes forFiber; the helper's fast path is the
    // volatile memo field load (no lock/allocation after memo), preserving
    // sole-site identity. The ADR's "no RTS call" refers to post-memo RTS
    // work, not call shape. Not a measured performance claim.
    out.put("myThreadId#", checked("myThreadId#", 0, 1, (cb, a, r) -> {
      cb.aload(1);
      cb.invokestatic(CD_THREADID, "forFiber", MT_FOR_FIBER);
      cb.astore(r[0]);
    }));
    // threadStatus#: ThreadId# -> State# s -> (# State# s, Int#, Int#, Int# #)
    // (2, 4, [UNLIFTED, VOID], [VOID, INT, INT, INT]). Single ThreadOps.status
    // snapshot call; the triple unpacks to the three int lanes in order.
    out.put("threadStatus#", checked("threadStatus#", 1, 3, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_THREADID);
      cb.invokestatic(CD_THREADOPS, "status", MT_STATUS);
      unpack(cb, r[0], 0, true);
      unpack(cb, r[1], 1, true);
      unpack(cb, r[2], 2, false);
    }));
    // killThread# is codegen-owned: the blocking handler above lowers it
    // (continuation install + status dispatch need Cont/Ctx). This stub
    // exists only so Primops.spec finds an emitter entry; the s2b probe
    // records its REFUSING payload like the MVar blocking stubs.
    out.put("killThread#", checked("killThread#", 2, 0, (cb, a, r) -> {
      throw new IllegalStateException("blocking killThread# must be emitted by Codegen");
    }));
    // labelThread#: ThreadId# -> ByteArray# -> State# s -> State# s
    // (3, 1, [UNLIFTED, UNLIFTED, VOID], [VOID]). The state arg is
    // zero-width; both carriers checkcast explicitly (the threadStatus#
    // holder precedent). Plain op: no result-bank clearing (the
    // shrinkMutableByteArray# VOID precedent; clearing is only for the
    // killThread# block handshake).
    out.put("labelThread#", checked("labelThread#", 2, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_THREADID);
      cb.aload(a[1]);
      cb.checkcast(CD_BYTEARRAY);
      cb.invokestatic(CD_THREADLABELOPS, "setLabel", MT_SET_LABEL);
    }));
    // threadLabel#: ThreadId# -> State# s -> (# State# s, Int#, ByteArray# #)
    // (2, 3, [UNLIFTED, VOID], [VOID, INT, UNLIFTED]). One label() call is
    // the atomic snapshot; the 1#-Just/0#-Nothing tag derives from that
    // reference (never a torn two-call read). Branch shape mirrors
    // casArray#; the Nothing arm stores null (native R2 = 0).
    out.put("threadLabel#", checked("threadLabel#", 1, 2, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_THREADID);
      cb.invokestatic(CD_THREADLABELOPS, "label", MT_LABEL);
      Label set = cb.newLabel();
      Label done = cb.newLabel();
      cb.dup();
      cb.ifnonnull(set);
      cb.pop();
      cb.lconst_0();
      cb.lstore(r[0]);
      cb.aconst_null();
      cb.astore(r[1]);
      cb.goto_(done);
      cb.labelBinding(set);
      cb.astore(r[1]);
      cb.lconst_1();
      cb.lstore(r[0]);
      cb.labelBinding(done);
    }));
    // isCurrentThreadBound#: State# RealWorld -> (# State# RealWorld, Int# #)
    // (1, 2, [VOID], [VOID, INT]). The state arg is zero-width; the
    // running fiber is local slot 1 (the myThreadId# precedent). The RTS
    // entry returns long (the isPinned precedent), stored directly.
    out.put("isCurrentThreadBound#", checked("isCurrentThreadBound#", 0, 1, (cb, a, r) -> {
      cb.aload(1);
      cb.invokestatic(CD_THREADLABELOPS, "isCurrentThreadBound", MT_IS_BOUND);
      cb.lstore(r[0]);
    }));
    return Map.copyOf(out);
  }

  /** Null every reference register: the VOID-result extent invariant. */
  private static void clearResultBank(CodeBuilder cb) {
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
  }

  private static void unpack(CodeBuilder cb, int slot, int index, boolean dup) {
    if (dup) {
      cb.dup();
    }
    cb.bipush(index);
    cb.iaload();
    cb.i2l();
    cb.lstore(slot);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return OWNED_KILL;
  }

  @Override
  public Set<String> controlEffects() {
    // Self-kill returns RAISE, unwinding the caller through the trampoline.
    return CONTROL_KILL;
  }

  /** B3 cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failKillThreadArity() {
    return new Codegen.Failure("killThread# expects ThreadId#, exception, and State# arguments");
  }

  /** B3 cold arm: target refusal construction lives off the hot path. */
  private static Codegen.Failure failKillThreadTid() {
    return new Codegen.Failure("killThread# expects a ThreadId# reference local");
  }

  /** B3 cold arm: exception refusal construction lives off the hot path. */
  private static Codegen.Failure failKillThreadExc() {
    return new Codegen.Failure("killThread# expects a lifted exception local");
  }

  /**
   * Blocking {@code killThread#}: ThreadId# → lifted exception → State# →
   * State#. Mirrors the MVar blocking shape (INV-STACK-003): non-tail
   * continuations push a return frame carrying live free variables before
   * the RTS call, and {@code f.next} is installed <em>before</em> {@link
   * ghcjvm.rts.KillThreadOps#killThread} runs (it requires the sender
   * continuation for every cross call, including fast/dead paths). The
   * returned dispatcher status is consumed exactly once: BLOCK bounces to
   * the scheduler (ContinueResume resumes into the frame or caller),
   * RAISE unwinds now (self-kill already armed), CONTINUE proceeds. The
   * kill is never reissued on resume.
   */
  private static void emitKillThreadBlocking(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    String name = "killThread#";
    List<Arg> args = op.args();
    if (args.size() != 3) {
      throw failKillThreadArity();
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 192);

    Codegen.Val tid = ctx.argVal(args.get(0), m);
    if (!tid.ref() || tid.local() == null) {
      throw failKillThreadTid();
    }
    Codegen.Val exc = ctx.argVal(args.get(1), m);
    if (!exc.ref() || exc.local() == null) {
      throw failKillThreadExc();
    }

    boolean nonTail = !(k instanceof Codegen.Tail);
    Codegen cg = m.codegen();
    Codegen.PushedReturnFrame retFrame = nonTail ? cg.pushReturnFrameForInline(k, m) : null;

    CodeBuilder cb = m.cb;
    // Normalize the VOID result extent: live values are already preserved
    // in the return frame above, so stale references (e.g. a preceding
    // tryReadMVar# result in r[0]) are cleared before the handshake.
    // Otherwise a BLOCK resume or CONTINUE into the VOID continuation
    // faults in liveExtentViolation on the stale slot.
    clearResultBank(cb);
    // f.next = ContinueResume.frame() before the handshake.
    cb.aload(1);
    cb.invokestatic(Codegen.CD_CONTINUE_RESUME, "frame", Codegen.MT_CONTINUE_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
    cb.aload(1);
    cb.aload(tid.local().slot());
    cb.aload(exc.local().slot());
    cb.invokestatic(CD_KILLTHREADOPS, "killThread", MT_KILLTHREAD);
    Label cont = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(cont);
    cb.ireturn(); // BLOCK — sender parked; ContinueResume resumes once
    cb.labelBinding(cont);
    Label raised = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.RAISE);
    cb.if_icmpne(raised);
    cb.ireturn(); // RAISE — unwind now; the raise is already armed
    cb.labelBinding(raised);
    cb.pop(); // CONTINUE (KillThreadOps never writes f.r[], so bank stays clear)

    if (nonTail) {
      if (retFrame != null) {
        Label bounceRet = cb.newLabel();
        cb.aload(1);
        cb.invokestatic(CD_KILLTHREADOPS, "canResumeInline", MT_CAN_RESUME);
        cb.ifeq(bounceRet);
        cg.emitBoundedTailReturnBlock(retFrame.returnLabel(), m);
        cb.labelBinding(bounceRet);
      }
      // Cold / checking fallback re-normalizes before returning Abi.RETURN.
      clearResultBank(cb);
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }

    // Tail: killThread# results are all VOID (no lanes); deliver nothing.
    clearResultBank(cb);
    ctx.deliver(NO_VALS, k, m);
  }
}
