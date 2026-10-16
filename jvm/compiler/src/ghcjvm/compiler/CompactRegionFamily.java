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

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("compactNew#", (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_OPS, "newRegion", MT_NEW);
      cb.astore(r[0]);
    });
    out.put("compactResize#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_OPS, "resize", MT_RESIZE);
    });
    out.put("compactSize#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_OPS, "size", MT_SIZE);
      cb.lstore(r[0]);
    });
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

  @Override
  public Set<String> controlEffects() {
    return Set.of();
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Codegen.Val v = ctx.argVal(args.get(i), m);
    if (!v.ref() || v.local() == null) {
      throw new Codegen.Failure(what + " expects a reference local");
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
    cb.getfield(Codegen.CD_FIBER, "w", CD_long.arrayType());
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
    String name = "compactContains#";
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192);
    if (args.size() != 3) {
      throw new Codegen.Failure(name + " expects Compact#, value, and State# arguments");
    }
    int region = refArg(ctx, args, 0, m, name + " region");
    int value = refArg(ctx, args, 1, m, name + " value");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(region);
    cb.aload(value);
    cb.invokestatic(CD_BLOCK, "contains", MT_FIBER_OO_I);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readWord0(cb, m), null)), k, m);
  }

  /**
   * {@code compactContainsAny#}: {@code a -> State# RealWorld -> Int#}. Straight-line:
   * the any-region bit arrives in {@code w[0]}.
   */
  private static void emitContainsAny(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "compactContainsAny#";
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192);
    if (args.size() != 2) {
      throw new Codegen.Failure(name + " expects value and State# arguments");
    }
    int value = refArg(ctx, args, 0, m, name + " value");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(value);
    cb.invokestatic(CD_BLOCK, "containsAny", MT_FIBER_O_I);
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
    String name = "compactGetFirstBlock#";
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 256);
    if (args.size() != 2) {
      throw new Codegen.Failure(name + " expects Compact# and State# arguments");
    }
    int region = refArg(ctx, args, 0, m, name + " region");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(region);
    cb.invokestatic(CD_BLOCK, "firstBlock", MT_FIBER_O_I);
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
   * {@code compactGetNextBlock#}: {@code Compact# -> Addr# -> State# RealWorld -> (Addr#,
   * Word#)}. Straight-line: like {@link #emitFirstBlock}, over the following group.
   */
  private static void emitNextBlock(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "compactGetNextBlock#";
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 256);
    if (args.size() != 3) {
      throw new Codegen.Failure(name + " expects Compact#, block, and State# arguments");
    }
    int region = refArg(ctx, args, 0, m, name + " region");
    int block = refArg(ctx, args, 1, m, name + " block");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(region);
    cb.aload(block);
    cb.invokestatic(CD_BLOCK, "nextBlock", MT_FIBER_OO_I);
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
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 256);
    if (args.size() != 3) {
      throw new Codegen.Failure(name + " expects size, previous, and State# arguments");
    }
    Codegen.Val size = ctx.argVal(args.get(0), m);
    if (size.ref()) {
      throw new Codegen.Failure(name + " expects a Word# size");
    }
    int previous = refArg(ctx, args, 1, m, name + " previous");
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
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 256);
    if (args.size() != 3) {
      throw new Codegen.Failure(name + " expects first block, root, and State# arguments");
    }
    int first = refArg(ctx, args, 0, m, name + " first block");
    int root = refArg(ctx, args, 1, m, name + " root");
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
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192);
    if (args.size() != 3) {
      throw new Codegen.Failure(name + " expects Compact#, root, and State# arguments");
    }
    int region = refArg(ctx, args, 0, m, name + " region");
    int root = refArg(ctx, args, 1, m, name + " root");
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
