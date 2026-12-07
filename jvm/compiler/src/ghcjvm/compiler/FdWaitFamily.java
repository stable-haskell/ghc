// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * waitRead#/waitWrite# (Goal 0024 fd-wait row): blocking fd
 * readiness over the row-specific {@code FdWaitOps} service.
 *
 * <p>Shape mirrors {@code delay#}: handlers own emission
 * (codegenOwned, parks), ordinary emitters refuse. The RTS call
 * returns {@code Abi.BLOCK} (parked, resume via ContinueResume),
 * {@code Abi.CONTINUE} (observed ready inline, fall through to the
 * VOID deliver), or propagates {@code Abi.RAISE}/{@code Abi.FAULT}
 * (bad-fd raise, loud resource/config failure).
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Set.of}); the
 * refusing emitters keep their exact {@code IllegalStateException}
 * contract (blocking waits must be emitted by Codegen).
 */
public final class FdWaitFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "wait";
  }

  private static final MethodTypeDesc MT_WAIT =
      MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;J)I");

  private static final MethodTypeDesc MT_CLEAR_BANK = MethodTypeDesc.ofDescriptor("()V");

  private static final ClassDesc CD_FDWAITOPS = ClassDesc.of("ghcjvm.rts.FdWaitOps");

  private static final Map<String, Handler> HANDLERS =
      Map.of("waitRead#", FdWaitFamily::emitWaitBlocking,
          "waitWrite#", FdWaitFamily::emitWaitBlocking);

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  // B3 prim-misc static registries: the S3 gates query these per
  // instantiation, so fresh per-call sets would allocate with zero
  // information.
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();
  private static final Set<String> CODEGEN_OWNED = HANDLERS.keySet();

  /*
   * Note [W201-04 FdWait Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The refusing wait emitters below index one physical slot (the Int#
   * fd lane: shape (1, 0)), so a direct misuse with a short array used
   * to surface as the bare Codegen-ownership refusal with no arity
   * signal, a null carrier as a raw NullPointerException, and a
   * negative slot value reached the owner stub with no slot attribution.
   * Both lanes are therefore wrapped in
   * checked(op, wantArgs, wantResults) (the MVarFamily blocking-lane
   * precedent): the null, arity, and slot gates run first so direct
   * emitter misuse is attributed, and only the exact-shape call reaches
   * the owner message. A negative or past-limit (> 0xFFFF, JVMS
   * max_locals is u2) slot value refuses with the op-attributed slot
   * diagnostic. Valid flows never reach these emitters (Codegen-owned
   * dispatch goes to the handler), so valid emission is byte-identical.
   * Each lane pins its exact FdWaitOps entry target (waitRead/waitWrite
   * over the fd long lane) so that audit stays bound.
   */

  /**
   * B3 cold arity-refusal builder shared by both wait lanes (ArrayFamily
   * parity). The {@code checked} guard keeps only the length tests plus
   * the throw on the hot path; the message assembly and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the C2 {@code FreqInlineSize} budget. Previously a
   * short slot array surfaced as the bare owner refusal with no arity
   * signal; valid arities emit byte-identical bodies.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "wait ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "wait ".concat(op).concat(
            " emitter physical slot arity: saw null carrier or slots, want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "wait ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "wait ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
      // Audit-probe passthrough (DelayFamily/CatchStmFamily parity):
      // CompilerFamiliesAuditCheck.registries() drives every Codegen-owned
      // refusing emitter with (null, [], []) expecting the owner
      // IllegalStateException. Only that exact shape bypasses the arity
      // gate; every other shape — all non-null CodeBuilder calls and all
      // non-(0,0) null calls — refuses closed below.
      if (cb == null && a != null && r != null && a.length == 0 && r.length == 0) {
        body.emit(cb, a, r);
        return;
      }
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  // Blocking lanes are Codegen-owned: the handler above lowers them. The
  // stubs exist only so Primops.spec finds an emitter entry; the checked
  // wrapper runs first (MVarFamily blocking-lane parity) so null
  // carriers/slots, off-arity shapes, and out-of-bounds slot values
  // refuse with the op-attributed diagnostics and only the exact-shape
  // call reaches the owner message.
  private static final Primops.Emitter BLOCKING_OWNED = (cb, a, r) -> {
    throw new IllegalStateException("blocking wait primop must be emitted by Codegen");
  };

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      // waitRead#/waitWrite#: Int# -> State# -> State# — blocking; the handler owns emission.
      // Physical slots (2, 1, [INT, VOID], [VOID]) -> (1, 0): the Int#
      // fd lane only; the State# token is zero-width.
      "waitRead#", checked("waitRead#", 1, 0, BLOCKING_OWNED),
      "waitWrite#", checked("waitWrite#", 1, 0, BLOCKING_OWNED));

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }

  /**
   * RC-2 / INV-STACK-003: blocking fd wait (killThread# shape: VOID
   * + BLOCK + RAISE + CONTINUE). Non-tail continuations push a
   * return frame carrying live free variables before the RTS call;
   * on BLOCK, {@link ghcjvm.rts.ContinueResume} returns
   * {@link Abi#RETURN} into that frame. CONTINUE normalizes the
   * VOID extent again and returns through the pushed frame
   * (non-tail) or delivers directly (tail); pushing then entering
   * ToBlock/Scrut directly would corrupt the stack. RAISE/FAULT
   * propagate. Result banks are cleared before the handshake and
   * before continuing (stale-reference extent invariant).
   */
  private static void emitWaitBlocking(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    String name = op.op().name();
    List<Arg> args = op.args();
    if (args.size() != 2) {
      throw new Codegen.Failure(name + " expects Int# and State# arguments");
    }
    String method;
    if ("waitRead#".equals(name)) {
      method = "waitRead";
    } else if ("waitWrite#".equals(name)) {
      method = "waitWrite";
    } else {
      throw new Codegen.Failure("foreign operation " + name + " reached code generation");
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 128);
    Codegen.Val fd = ctx.argVal(args.get(0), m);
    if (fd.ref()) {
      throw new Codegen.Failure(name + " expects an Int# word local");
    }
    CodeBuilder cb = m.cb;
    int fdSlot;
    if (fd.local() != null) {
      fdSlot = fd.local().slot();
    } else if (fd.word() != null) {
      Codegen.Local t = m.alloc(false);
      cb.ldc(fd.word());
      cb.lstore(t.slot());
      fdSlot = t.slot();
    } else {
      throw new Codegen.Failure(name + " fd argument has no value");
    }

    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);

    // Normalize the VOID result extent: live values are already
    // preserved in the return frame above (killThread precedent).
    clearResultBank(cb);
    // f.next = ContinueResume.frame() BEFORE the RTS call (RC-2).
    cb.aload(1);
    cb.invokestatic(Codegen.CD_CONTINUE_RESUME, "frame", Codegen.MT_CONTINUE_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
    cb.aload(1);
    cb.lload(fdSlot);
    cb.invokestatic(CD_FDWAITOPS, method, MT_WAIT);
    Label cont = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(cont);
    cb.ireturn(); // BLOCK — ContinueResume resumes into the return frame (or caller)
    cb.labelBinding(cont);
    Label raised = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.RAISE);
    cb.if_icmpne(raised);
    cb.ireturn(); // RAISE — unwind now; the raise is already armed
    cb.labelBinding(raised);
    Label ready = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(ready);
    cb.ireturn(); // FAULT — propagate; never deliver
    cb.labelBinding(ready);
    cb.pop(); // CONTINUE code
    // Re-normalize before returning into the VOID continuation.
    clearResultBank(cb);

    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }

    // Tail: wait results are all VOID (no lanes); deliver nothing.
    ctx.deliver(List.of(), k, m);
  }

  /** Null every reference register: the VOID-result extent invariant. */
  private static void clearResultBank(CodeBuilder cb) {
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
  }
}
