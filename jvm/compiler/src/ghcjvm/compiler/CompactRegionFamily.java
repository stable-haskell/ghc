// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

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
 * The compact family (Goal 0028): the empty-region {@code compactNew#} ({@code Word# ->
 * State# RealWorld -> (# State# RealWorld, Compact# #)}), {@code compactResize#} ({@code
 * Compact# -> Word# -> State# RealWorld -> State# RealWorld}), and {@code compactSize#}
 * ({@code Compact# -> State# RealWorld -> (# State# RealWorld, Word# #)}) plain emitters,
 * plus the eight codegen-owned remaining primops over {@link
 * ghcjvm.rts.CompactBlockOps}: {@code compactContains#} ({@code Compact# -> a -> State#
 * RealWorld -> (# State# RealWorld, Int# #)}), {@code compactContainsAny#} ({@code a ->
 * State# RealWorld -> (# State# RealWorld, Int# #)}), {@code compactGetFirstBlock#}
 * ({@code Compact# -> State# RealWorld -> (# State# RealWorld, Addr#, Word# #)}), {@code
 * compactGetNextBlock#} ({@code Compact# -> Addr# -> State# RealWorld -> (# State#
 * RealWorld, Addr#, Word# #)}), {@code compactAllocateBlock#} ({@code Word# -> Addr# ->
 * State# RealWorld -> (# State# RealWorld, Addr# #)}), {@code compactFixupPointers#}
 * ({@code Addr# -> Addr# -> State# RealWorld -> (# State# RealWorld, Compact#, Addr#
 * #)}), {@code compactAdd#} and {@code compactAddWithSharing#} ({@code Compact# -> a ->
 * State# RealWorld -> (# State# RealWorld, a #)}).
 *
 * <p>Lane mapping: {@code Word#}/{@code Int#} ride the long lane, {@code Compact#},
 * {@code Addr#}, and {@code a} ride the object lane (opaque carriers, never inspected by
 * generated code), and {@code State# RealWorld} is zero-width ({@code VOID}, erased from
 * both slot arrays). The three original emitters stay one exact static call each into
 * {@link ghcjvm.rts.CompactRegionOps}:
 * <ul>
 *   <li>{@code compactNew#}: {@code lload size; newRegion(J)Object; astore carrier}.</li>
 *   <li>{@code compactResize#}: {@code aload carrier; lload size; resize(Object;J)V} (no value
 *       to deliver; the result tuple is {@code State#} alone).</li>
 *   <li>{@code compactSize#}: {@code aload carrier; size(Object)J; lstore bytes}.</li>
 * </ul>
 *
 * <p>The eight remaining primops are codegen-owned handlers (never plain emitters): every
 * {@code CompactBlockOps} entry can refuse with {@link Abi#FAULT}, so the call needs
 * status dispatch. Straight-line like {@code deRefWeak#} and {@code closureSize#}: no
 * bounce, no resume frame, no parking. Each handler pushes the return frame when
 * non-tail, dispatches {@code FAULT} immediately, and delivers the fiber registers on
 * {@code RETURN} ({@code w[0]} for the two membership bits, {@code r[0]}/{@code w[0]} for
 * the block walks, {@code r[0]} for allocation and the two adds, {@code r[0]}/{@code r[1]}
 * for fixup). No argument is checked by cast: the RTS kind gates refuse precisely
 * ({@code REFUSED}) while a {@code checkcast} would throw an uncaught Java exception.
 *
 * <p>No handlers, no codegen-owned names, and no control effects beyond the eight
 * dispatched names: {@code ReadWriteEffect} ordering is a Spec/admission property, and
 * Spec plus registration in {@code Primops} are coordinator-owned (this class only
 * supplies the handlers plus throwing emitter stubs). The checks' local Specs mirror the
 * expected registration shapes ({@code Compact#} as an opaque reference-lane carrier per
 * the {@code StablePtrFamily} precedent, never inspected by generated code) without
 * registering anything.
 */
public final class CompactRegionFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "compactregion";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("compactContains#", CompactRegionFamily::emitContains);
    out.put("compactContainsAny#", CompactRegionFamily::emitContainsAny);
    out.put("compactGetFirstBlock#", CompactRegionFamily::emitFirstBlock);
    out.put("compactGetNextBlock#", CompactRegionFamily::emitNextBlock);
    out.put("compactAllocateBlock#", CompactRegionFamily::emitAllocateBlock);
    out.put("compactFixupPointers#", CompactRegionFamily::emitFixupPointers);
    out.put("compactAdd#", CompactRegionFamily::emitAdd);
    out.put("compactAddWithSharing#", CompactRegionFamily::emitAddWithSharing);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.CompactRegionOps");
  private static final ClassDesc CD_BLOCK = ClassDesc.of("ghcjvm.rts.CompactBlockOps");
  private static final MethodTypeDesc MT_NEW =
      MethodTypeDesc.of(CD_Object, CD_long);
  private static final MethodTypeDesc MT_RESIZE =
      MethodTypeDesc.of(CD_void, CD_Object, CD_long);
  private static final MethodTypeDesc MT_SIZE =
      MethodTypeDesc.of(CD_long, CD_Object);
  private static final MethodTypeDesc MT_FIBER_O_I =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_Object);
  private static final MethodTypeDesc MT_FIBER_OO_I =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_FIBER_JO_I =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_long, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [B3 Compact-Region Emitter Slot Arity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The plain emitters index the physical slot arrays directly
   * (compactNew# reads a[0] and stores r[0], compactResize# reads
   * a[0..1], compactSize# reads a[0] and stores r[0]), so a short array
   * used to surface as the JVM's own bounds refusal with no op
   * attribution, a null array as a raw NullPointerException, while a
   * long array was silently admitted. Every plain row is therefore
   * wrapped in checked(op, wantArgs, wantResults) (the
   * StmFamily/ArrayFamily precedent): an off-arity or null array refuses
   * closed with an IllegalArgumentException naming the op and the
   * saw/want shapes (a null side saws -1, never 0, so it cannot alias
   * the compactResize# zero-result shape), a null builder refuses with
   * the same attributed shape, and an exact-arity call with a negative
   * or past-limit slot value (JVMS max_locals is u2) refuses with the
   * op-attributed slot diagnostic. Only exact-arity, in-bounds calls
   * delegate. Valid arities emit byte-identical bodies
   * (CompactRegionFamilyCheck stays green).
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "compactregion ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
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
        "compactregion ".concat(op).concat(" emitter slot index out of bounds: ")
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
          "compactregion ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (cb == null) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("compactNew#", checked("compactNew#", 1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_OPS, "newRegion", MT_NEW);
      cb.astore(r[0]);
    }));
    out.put("compactResize#", checked("compactResize#", 2, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_OPS, "resize", MT_RESIZE);
    }));
    out.put("compactSize#", checked("compactSize#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_OPS, "size", MT_SIZE);
      cb.lstore(r[0]);
    }));
    // Codegen-owned: FAULT status dispatch cannot live in a plain emitter.
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, (cb, a, r) -> {
        throw new IllegalStateException("compactregion " + op + " must be emitted by Codegen");
      });
    }
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return HANDLERS.keySet();
  }

  /**
   * B3-CODEGEN-CLOSURE: the control-effect set is frozen, so one static
   * instance serves every query instead of a fresh {@code Set.of} per call.
   */
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }

  /**
   * B3 hoisted array descriptor: the word reader below allocated the
   * {@code long[]} carrier type per emission; the shape is frozen, so one
   * constant serves every site.
   */
  private static final ClassDesc CD_LONG_ARR = CD_long.arrayType();

  /** B3 cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failCompactArity(String name, String expectation) {
    return new Codegen.Failure(name + " expects " + expectation);
  }

  /** B3 cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failCompactRef(String name, String role) {
    return new Codegen.Failure(name + " " + role + " expects a reference local");
  }

  /**
   * Fail-closed op/arg-list read: a null op or a null arg list refuses with the handler's
   * arity diagnostic instead of throwing a raw {@link NullPointerException}. Guards resolve
   * before any frame push, so refusals still emit no bytes.
   */
  private static List<Arg> requireOpArgs(OpE op, String name, String expectation)
      throws Codegen.Failure {
    if (op == null || op.args() == null) {
      throw failCompactArity(name, expectation);
    }
    return op.args();
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String name,
      String role) throws Codegen.Failure {
    Arg arg = args.get(i);
    if (arg == null) {
      throw failCompactRef(name, role);
    }
    Codegen.Val v = ctx.argVal(arg, m);
    if (!v.ref() || v.local() == null) {
      throw failCompactRef(name, role);
    }
    return v.local().slot();
  }

  /** Dispatch a straight-line RTS status on the stack: {@code FAULT} returns. */
  private static void dispatchSimple(CodeBuilder cb) {
    Label notFault = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(notFault);
    cb.ireturn();
    cb.labelBinding(notFault);
    cb.pop();
  }

  /** Read {@code f.w[0]} into a fresh word local. */
  private static Codegen.Local readWord0(CodeBuilder cb, Codegen.Method m) {
    Codegen.Local r = m.alloc(false);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "w", CD_LONG_ARR);
    cb.iconst_0();
    cb.laload();
    cb.lstore(r.slot());
    return r;
  }

  /** Read {@code f.r[0]} into a fresh reference local. */
  private static Codegen.Local readRef0(CodeBuilder cb, Codegen.Method m) {
    Codegen.Local r = m.alloc(true);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_0();
    cb.aaload();
    cb.astore(r.slot());
    return r;
  }

  /** Read {@code f.r[1]} into a fresh reference local. */
  private static Codegen.Local readRef1(CodeBuilder cb, Codegen.Method m) {
    Codegen.Local r = m.alloc(true);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_1();
    cb.aaload();
    cb.astore(r.slot());
    return r;
  }

  /**
   * {@code compactContains#}: {@code Compact# -> a -> State# RealWorld -> Int#}.
   * Straight-line: the membership bit arrives in {@code w[0]}.
   */
  private static void emitContains(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    emitMembershipLike(op, k, m, ctx, "compactContains#", "contains",
        "Compact#, value, and State# arguments", 2);
  }

  /**
   * {@code compactContainsAny#}: {@code a -> State# RealWorld -> Int#}. Straight-line:
   * the any-region bit arrives in {@code w[0]}.
   */
  private static void emitContainsAny(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    emitMembershipLike(op, k, m, ctx, "compactContainsAny#", "containsAny",
        "value and State# arguments", 1);
  }

  /**
   * B3 shared membership lowering: the two membership bits differ only in
   * the RTS entry and in whether the region carrier precedes the value;
   * arity validation, status dispatch, and the {@code w[0]} delivery are
   * one shape. Guards resolve before any frame push, so refusals still
   * emit no bytes.
   */
  private static void emitMembershipLike(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx,
      String name, String entry, String expectation, int refArgs) throws Codegen.Failure {
    List<Arg> args = requireOpArgs(op, name, expectation);
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 192);
    if (args.size() != refArgs + 1) {
      throw failCompactArity(name, expectation);
    }
    int region = refArgs == 2 ? refArg(ctx, args, 0, m, name, "region") : -1;
    int value = refArg(ctx, args, refArgs == 2 ? 1 : 0, m, name, "value");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    if (refArgs == 2) {
      cb.aload(region);
    }
    cb.aload(value);
    cb.invokestatic(CD_BLOCK, entry, refArgs == 2 ? MT_FIBER_OO_I : MT_FIBER_O_I);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readWord0(cb, m), null)), k, m);
  }

  /**
   * {@code compactGetFirstBlock#}: {@code Compact# -> State# RealWorld -> (Addr#,
   * Word#)}. Straight-line: the handle arrives in {@code r[0]}, utilized bytes in {@code
   * w[0]}.
   */
  private static void emitFirstBlock(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    emitBlockWalkLike(op, k, m, ctx, "compactGetFirstBlock#", "firstBlock",
        "Compact# and State# arguments", 1);
  }

  /**
   * {@code compactGetNextBlock#}: {@code Compact# -> Addr# -> State# RealWorld -> (Addr#,
   * Word#)}. Straight-line: like {@link #emitFirstBlock}, over the following group.
   */
  private static void emitNextBlock(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    emitBlockWalkLike(op, k, m, ctx, "compactGetNextBlock#", "nextBlock",
        "Compact#, block, and State# arguments", 2);
  }

  /**
   * B3 shared block-walk lowering: the two walks differ only in the RTS
   * entry and in whether the cursor block follows the region; arity
   * validation, status dispatch, and the {@code r[0]}/{@code w[0]}
   * delivery are one shape. Guards resolve before any frame push, so
   * refusals still emit no bytes.
   */
  private static void emitBlockWalkLike(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx,
      String name, String entry, String expectation, int refArgs) throws Codegen.Failure {
    List<Arg> args = requireOpArgs(op, name, expectation);
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 256);
    if (args.size() != refArgs + 1) {
      throw failCompactArity(name, expectation);
    }
    int region = refArg(ctx, args, 0, m, name, "region");
    int block = refArgs == 2 ? refArg(ctx, args, 1, m, name, "block") : -1;
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(region);
    if (refArgs == 2) {
      cb.aload(block);
    }
    cb.invokestatic(CD_BLOCK, entry, refArgs == 2 ? MT_FIBER_OO_I : MT_FIBER_O_I);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readRef0(cb, m), null),
        new Codegen.Val(readWord0(cb, m), null)), k, m);
  }

  /**
   * {@code compactAllocateBlock#}: {@code Word# -> Addr# -> State# RealWorld -> Addr#}.
   * Straight-line: the import handle arrives in {@code r[0]}. The size rides the word
   * lane as a local or a constant.
   */
  private static void emitAllocateBlock(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "compactAllocateBlock#";
    List<Arg> args = requireOpArgs(op, name, "size, previous, and State# arguments");
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 256);
    if (args.size() != 3) {
      throw failCompactArity(name, "size, previous, and State# arguments");
    }
    Arg sizeArg = args.get(0);
    if (sizeArg == null) {
      throw failCompactArity(name, "a Word# size");
    }
    Codegen.Val size = ctx.argVal(sizeArg, m);
    if (size.ref()) {
      throw failCompactArity(name, "a Word# size");
    }
    int previous = refArg(ctx, args, 1, m, name, "previous");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    if (size.local() != null) {
      cb.lload(size.local().slot());
    } else {
      cb.ldc(size.word());
    }
    cb.aload(previous);
    cb.invokestatic(CD_BLOCK, "allocateBlock", MT_FIBER_JO_I);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readRef0(cb, m), null)), k, m);
  }

  /**
   * {@code compactFixupPointers#}: {@code Addr# -> Addr# -> State# RealWorld -> (Compact#,
   * Addr#)}. Straight-line status dispatch over an always-refusing RTS entry: {@code
   * FAULT} returns, and the unreachable {@code RETURN} path would deliver {@code r[0]}
   * and {@code r[1]}.
   */
  private static void emitFixupPointers(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "compactFixupPointers#";
    List<Arg> args = requireOpArgs(op, name, "first block, root, and State# arguments");
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 256);
    if (args.size() != 3) {
      throw failCompactArity(name, "first block, root, and State# arguments");
    }
    int first = refArg(ctx, args, 0, m, name, "first block");
    int root = refArg(ctx, args, 1, m, name, "root");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(first);
    cb.aload(root);
    cb.invokestatic(CD_BLOCK, "fixupPointers", MT_FIBER_OO_I);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readRef0(cb, m), null),
        new Codegen.Val(readRef1(cb, m), null)), k, m);
  }

  /**
   * {@code compactAdd#}: {@code Compact# -> a -> State# RealWorld -> a}. Straight-line:
   * the copy arrives in {@code r[0]}.
   */
  private static void emitAdd(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    emitAddLike(op, k, m, ctx, "compactAdd#", "add");
  }

  /**
   * {@code compactAddWithSharing#}: {@code Compact# -> a -> State# RealWorld -> a}.
   * Straight-line: like {@link #emitAdd}, with sharing.
   */
  private static void emitAddWithSharing(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    emitAddLike(op, k, m, ctx, "compactAddWithSharing#", "addWithSharing");
  }

  /** Shared add lowering: the two adds differ only in the RTS entry called. */
  private static void emitAddLike(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx,
      String name, String entry) throws Codegen.Failure {
    List<Arg> args = requireOpArgs(op, name, "Compact#, root, and State# arguments");
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 192);
    if (args.size() != 3) {
      throw failCompactArity(name, "Compact#, root, and State# arguments");
    }
    int region = refArg(ctx, args, 0, m, name, "region");
    int root = refArg(ctx, args, 1, m, name, "root");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(region);
    cb.aload(root);
    cb.invokestatic(CD_BLOCK, entry, MT_FIBER_OO_I);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readRef0(cb, m), null)), k, m);
  }
}
