// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import ghcjvm.compiler.IntFamily;
import ghcjvm.compiler.Primops;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.function.IntSupplier;

/**
 * Retained product API writer for IR v0: lowers a finished
 * {@link IrV0.IrFunc} worker to one static {@code (long) -> long} method
 * body. This is the only file of the API-writer slice that touches the
 * product bytecode writer ({@link ClassFile}); transport and builder
 * files stay bytecode-free.
 *
 * <p>Every {@code PrimAddInt} node computes the reference {@code +#}
 * addition (the {@code load}/{@code load}/{@code ladd}/{@code lstore}
 * shape of the {@link IntFamily} {@code +#} emitter, never a
 * reimplemented add). Operands already resident in long locals route
 * through the reference emitter itself; a single-use {@code Param} /
 * {@code ConstI64} leaf operand loads from its home (the caller argument
 * slot / {@code ldc}) instead of a spill slot (Wave 43 slice 8: the IR
 * type already guarantees these leaves are side-effect-free values, so
 * the store/load round-trip is dead density on the shared inline path).
 * A single-use non-root {@code PrimAddInt} intermediate likewise never
 * touches a spill slot (Wave 43 slice 10): the consumer materializes it
 * recursively on the operand stack, so an add chain of any length
 * compiles to one flat {@code load}/{@code ladd} sequence with a single
 * terminal store instead of one store/load round-trip per link. A
 * single-use non-root {@code PrimAddInt} whose two operands are both
 * {@code ConstI64} leaves folds further to one {@code ldc} of the
 * wrapped sum (Wave 43 slice 12): the add of two constants is itself a
 * constant, so the {@code ldc}/{@code ldc}/{@code ladd} triple is dead
 * density. Java {@code long} {@code +} wraps mod 2^64 exactly like the
 * reference {@code ladd}, so the folded value is identical on the
 * 64-bit machine model. A {@code PrimAddInt} with one {@code ConstI64}
 * {@code 0} operand folds to its other operand alone (Wave 43 slice
 * 14): {@code 0} is the additive identity of the 64-bit model, so
 * {@code x + 0 == 0 + x == x} for every {@code long} including
 * wraparound boundaries, and the {@code ldc 0}/{@code ladd} pair is
 * dead density on both the forwarded materialization path and the
 * resident definition site (which becomes a plain copy). A
 * {@code PrimAddInt} nested over a single-use non-root forwarded
 * {@code PrimAddInt} that carries exactly one {@code ConstI64}
 * operand merges the two constants into one {@code ldc} of the
 * wrapped sum (Wave 43 slice 16): 64-bit {@code long} {@code +} is
 * associative mod 2^64 exactly like the reference {@code ladd}, so
 * {@code (v + c1) + c2 == v + (c1 + c2)} on either operand side for
 * every {@code long} including wraparound boundaries, and one
 * {@code ldc}/{@code ladd} pair is dead density on both the
 * forwarded materialization path and the resident definition site.
 * A standalone method worker never needs the root's spill slot
 * (Wave 43 slice 18): the root has no consumer to load it, so the
 * method body materializes the root directly on the operand stack
 * and returns -- a {@code Param} root is one {@code lload}, a
 * {@code ConstI64} root one canonical long load, and a
 * {@code PrimAddInt} root the same fold-priority operand replay
 * ({@code const+const} to one canonical long load, identity to its
 * survivor, chained-constant merge to survivor plus one merged
 * canonical long load, else both operands plus one {@code ladd})
 * with no terminal store/load. The replayed
 * prefix is exactly the reference {@code IntFamily} {@code +#}
 * emitter ({@code lload}/{@code lload}/{@code ladd}) minus its
 * store, on the same side-effect-free nodes in the same operand
 * order, so the returned value is identical for every {@code long}.
 * Every long-constant load routes through the canonical loader
 * (Wave 43 slice 20): {@code 0L} emits the single-byte
 * {@code lconst_0} instead of the three-byte {@code ldc2_w} a bare
 * {@code CodeBuilder.ldc(0L)} emits, with no constant-pool entry
 * either, so each zero load sheds two code bytes plus one pool
 * slot. The dispatch compares only the immediate against the
 * all-zero long -- no program, symbol, or posture names
 * participate -- and the pushed value is identical. {@code 1L}
 * deliberately keeps its {@code ldc2_w}: canonicalizing it would
 * move the slice-18 {@code plusOne}/{@code chain3} regression pins,
 * so it stays a later re-baselining slice.
 *
 * <p>Fail-closed: the function is first replayed through a fresh
 * {@link IrV0.Builder} in index order, so every builder refusal
 * (R3/R5/R6/R7/R8/R9/R11/R13) still binds this path even though the
 * record constructor is public. The single-method shape additionally
 * requires at most one param (index 0, the method argument); anything
 * else, an unknown opcode, or a missing {@code +#} emitter is refused
 * with {@link IrV0.Refused}.
 */
public final class IrBodyEmitter {
  private IrBodyEmitter() {}

  /**
   * Emits the method body of {@code func} into {@code cb}: the method
   * argument (slot 0) feeds param 0, every non-root node {@code i}
   * lands in long local {@code 2 + 2 * i} exactly like
   * {@link #emitInline} (same use-count forwarding, same fold
   * priority, same allocator order), and the root materializes
   * directly on the operand stack followed by {@code lreturn} (Wave
   * 43 slice 18: the root has no consumer, so its terminal
   * store/load round-trip is dead density on every worker shape).
   * A {@code Param} root is one {@code lload}, a {@code ConstI64}
   * root one canonical long load, and a {@code PrimAddInt} root the
   * same fold-priority replay the definition site uses
   * ({@code const+const} to one canonical long load, identity to its
   * survivor, chained-constant merge to survivor plus one merged
   * canonical long load, else both operands plus one {@code ladd})
   * with no terminal store. The
   * replayed prefix is the reference {@code IntFamily} {@code +#}
   * prefix ({@code lload}/{@code lload}/{@code ladd}) minus its
   * store, over the same side-effect-free nodes in operand order.
   *
   * <p>Fail-closed exactly like {@link #emitInline}: null inputs
   * refuse, the function is replayed through a fresh
   * {@link IrV0.Builder}, the rebuild must equal {@code func}, at
   * most one param (index 0) is allowed, an unknown opcode refuses,
   * and a missing {@code +#} emitter refuses.
   */
  public static void emitBody(CodeBuilder cb, IrV0.IrFunc func) {
    if (cb == null || func == null) {
      throw new IrV0.Refused("emitter null body or function");
    }
    Primops.Emitter add = new IntFamily().emitters().get("+#");
    if (add == null) {
      throw new IrV0.Refused("emitter reference +# emitter missing");
    }
    validate(func);
    int size = func.nodes().size();
    int[] slot = new int[size];
    for (int i = 0; i < size; i++) {
      slot[i] = 2 + 2 * i;
    }
    // Same single-use forwarding as emitInline: a Param/ConstI64 leaf
    // or PrimAddInt intermediate with exactly one consumer that is not
    // the root never needs its spill. use counts come straight from
    // the validated operand edges; the dispatch is purely structural.
    int[] uses = new int[size];
    for (IrV0.Node n : func.nodes()) {
      if (n.opcode() == IrV0.OP_PRIM_ADD_INT) {
        for (int op : n.operands()) {
          uses[op]++;
        }
      }
    }
    boolean[] forwarded = new boolean[size];
    for (int i = 0; i < size; i++) {
      int opcode = func.nodes().get(i).opcode();
      forwarded[i] = uses[i] == 1 && i != func.root()
          && (opcode == IrV0.OP_PARAM || opcode == IrV0.OP_CONST_I64
              || opcode == IrV0.OP_PRIM_ADD_INT);
    }
    for (int i = 0; i < size; i++) {
      if (i == func.root()) {
        continue;
      }
      IrV0.Node n = func.nodes().get(i);
      switch (n.opcode()) {
        case IrV0.OP_PARAM -> {
          if (!forwarded[i]) {
            cb.lload(0);
            cb.lstore(slot[i]);
          }
        }
        case IrV0.OP_CONST_I64 -> {
          if (!forwarded[i]) {
            ldcLong(cb, n.imm());
            cb.lstore(slot[i]);
          }
        }
        case IrV0.OP_PRIM_ADD_INT -> {
          if (forwarded[i]) {
            continue;
          }
          int[] ops = n.operands();
          int surviving = identityOther(func, ops);
          if (surviving >= 0) {
            emitValue(cb, func, slot, forwarded, 0, surviving);
            cb.lstore(slot[i]);
            continue;
          }
          long[] merged = {0L};
          int mergedFrom = mergeOther(func, forwarded, ops, merged);
          if (mergedFrom >= 0) {
            emitValue(cb, func, slot, forwarded, 0, mergedFrom);
            ldcLong(cb, merged[0]);
            cb.ladd();
            cb.lstore(slot[i]);
            continue;
          }
          if (!forwarded[ops[0]] && !forwarded[ops[1]]) {
            add.emit(cb, new int[] {slot[ops[0]], slot[ops[1]]},
                new int[] {slot[i]});
          } else {
            emitValue(cb, func, slot, forwarded, 0, ops[0]);
            emitValue(cb, func, slot, forwarded, 0, ops[1]);
            cb.ladd();
            cb.lstore(slot[i]);
          }
        }
        default -> throw new IrV0.Refused("emitter unknown opcode " + n.opcode());
      }
    }
    // Wave 43 slice 18: the root has no consumer, so it never spills.
    // A Param root loads the argument, a ConstI64 root loads its home
    // constant, and a PrimAddInt root replays the definition-site
    // fold priority (const+const, identity, chained-constant merge,
    // else operand order plus one ladd) directly onto the stack.
    IrV0.Node root = func.nodes().get(func.root());
    switch (root.opcode()) {
      case IrV0.OP_PARAM -> cb.lload(0);
      case IrV0.OP_CONST_I64 -> ldcLong(cb, root.imm());
      case IrV0.OP_PRIM_ADD_INT -> {
        int[] ops = root.operands();
        IrV0.Node lhs = func.nodes().get(ops[0]);
        IrV0.Node rhs = func.nodes().get(ops[1]);
        if (lhs.opcode() == IrV0.OP_CONST_I64
            && rhs.opcode() == IrV0.OP_CONST_I64) {
          ldcLong(cb, lhs.imm() + rhs.imm());
        } else {
          int surviving = identityOther(func, ops);
          if (surviving >= 0) {
            emitValue(cb, func, slot, forwarded, 0, surviving);
          } else {
            long[] merged = {0L};
            int mergedFrom = mergeOther(func, forwarded, ops, merged);
            if (mergedFrom >= 0) {
              emitValue(cb, func, slot, forwarded, 0, mergedFrom);
              ldcLong(cb, merged[0]);
              cb.ladd();
            } else {
              emitValue(cb, func, slot, forwarded, 0, ops[0]);
              emitValue(cb, func, slot, forwarded, 0, ops[1]);
              cb.ladd();
            }
          }
        }
      }
      default -> throw new IrV0.Refused("emitter unknown opcode " + root.opcode());
    }
    cb.lreturn();
  }

  /**
   * Inlines the body of {@code func} into the caller's code ({@code cb})
   * without returning and without building any method or class: a
   * single-use {@code Param} / {@code ConstI64} leaf that is not the root
   * loads from its home (the caller's {@code argumentWordSlot} /
   * canonical long load) at its single consumer, every other node lands in a
   * caller-allocated long local, and the result word slot (holding the
   * root value) is returned for the caller to load.
   *
   * <p>The caller owns every local: {@code argumentWordSlot} must already
   * hold the argument word on entry, and {@code allocateWordLocal} must
   * supply one category-2 long slot per call (exactly
   * {@code func.nodes().size()} calls, in node-index order, forwarded
   * leaves included: the retained allocator contract is unchanged, so the
   * dead slot of a forwarded leaf costs nothing but a counter step while
   * the code bytes shrink); production callers pass their own method
   * allocator (Codegen's {@code m} allocator, not a separate cursor).
   * {@code CodeBuilder.allocateLocal} returns the slot as an {@code int}
   * directly.
   *
   * <p>Forwarding is purely use-count driven (one consumer, non-root,
   * leaf or {@code PrimAddInt} opcode): no benchmark, symbol, or posture
   * names participate, and multi-use or root nodes keep the resident
   * spill so shared values still load from one slot. A forwarded
   * intermediate over two {@code ConstI64} operands folds to one
   * {@code ldc} of the wrapped sum (Wave 43 slice 12); the fold
   * dispatches on operand opcodes only, never on specific constant
   * values. An add with one {@code ConstI64} {@code 0} operand folds
   * to its other operand alone at either site (Wave 43 slice 14), so
   * a forwarded identity materializes just the surviving operand and
   * a resident or root identity definition becomes a plain copy; the
   * dispatch tests the operand opcode plus the additive identity
   * {@code 0} only, never benchmark, symbol, or workload constants.
   * An add of a {@code ConstI64} over a single-use non-root forwarded
   * intermediate carrying exactly one {@code ConstI64} merges the two
   * constants into one {@code ldc} of the wrapped sum at either site
   * (Wave 43 slice 16): a forwarded chained add materializes the
   * surviving operand plus one merged constant and a single
   * {@code ladd}, and a resident or root chained definition does the
   * same before its terminal store. The merge dispatches on operand
   * opcodes and the forwarded bit only and sums whatever constants
   * are there, never benchmark, symbol, or workload constants.
   * Nodes on this path
   * are side-effect-free by construction (no eval, enter, or update),
   * so materializing a forwarded node at its consumer in operand order
   * preserves semantics; the recursion depth is bounded by the
   * {@code MAX_NODES} function size.
   *
   * <p>Fail-closed exactly like {@link #emitBody}: null inputs refuse, the
   * function is replayed through a fresh {@link IrV0.Builder} in index
   * order (every builder refusal still binds), the rebuild must equal
   * {@code func}, at most one param (index 0) is allowed, an unknown
   * opcode refuses, and a missing {@code +#} emitter refuses.
   */
  public static int emitInline(CodeBuilder cb, IrV0.IrFunc func,
      int argumentWordSlot, IntSupplier allocateWordLocal) {
    if (cb == null || func == null || allocateWordLocal == null) {
      throw new IrV0.Refused("emitter null inline body, function, or allocator");
    }
    Primops.Emitter add = new IntFamily().emitters().get("+#");
    if (add == null) {
      throw new IrV0.Refused("emitter reference +# emitter missing");
    }
    validate(func);
    int size = func.nodes().size();
    int[] slot = new int[size];
    for (int i = 0; i < size; i++) {
      slot[i] = allocateWordLocal.getAsInt();
    }
    // Wave 43 slices 8+10: single-use forwarding. A Param/ConstI64 leaf
    // or PrimAddInt intermediate with exactly one consumer that is not
    // the root never needs its spill: the consumer materializes the home
    // value (argument slot / ldc) or the intermediate (recursively, on
    // the operand stack) directly. Use counts come straight from the
    // validated operand edges (forward references are already refused by
    // validate), so the decision is purely structural.
    int[] uses = new int[size];
    for (IrV0.Node n : func.nodes()) {
      if (n.opcode() == IrV0.OP_PRIM_ADD_INT) {
        for (int op : n.operands()) {
          uses[op]++;
        }
      }
    }
    boolean[] forwarded = new boolean[size];
    for (int i = 0; i < size; i++) {
      int opcode = func.nodes().get(i).opcode();
      forwarded[i] = uses[i] == 1 && i != func.root()
          && (opcode == IrV0.OP_PARAM || opcode == IrV0.OP_CONST_I64
              || opcode == IrV0.OP_PRIM_ADD_INT);
    }
    for (int i = 0; i < size; i++) {
      IrV0.Node n = func.nodes().get(i);
      switch (n.opcode()) {
        case IrV0.OP_PARAM -> {
          if (!forwarded[i]) {
            cb.lload(argumentWordSlot);
            cb.lstore(slot[i]);
          }
        }
        case IrV0.OP_CONST_I64 -> {
          if (!forwarded[i]) {
            ldcLong(cb, n.imm());
            cb.lstore(slot[i]);
          }
        }
        case IrV0.OP_PRIM_ADD_INT -> {
          if (forwarded[i]) {
            continue;
          }
          int[] ops = n.operands();
          int surviving = identityOther(func, ops);
          if (surviving >= 0) {
            emitValue(cb, func, slot, forwarded, argumentWordSlot, surviving);
            cb.lstore(slot[i]);
            continue;
          }
          long[] merged = {0L};
          int mergedFrom = mergeOther(func, forwarded, ops, merged);
          if (mergedFrom >= 0) {
            emitValue(cb, func, slot, forwarded, argumentWordSlot, mergedFrom);
            ldcLong(cb, merged[0]);
            cb.ladd();
            cb.lstore(slot[i]);
            continue;
          }
          if (!forwarded[ops[0]] && !forwarded[ops[1]]) {
            add.emit(cb, new int[] {slot[ops[0]], slot[ops[1]]},
                new int[] {slot[i]});
          } else {
            emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[0]);
            emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[1]);
            cb.ladd();
            cb.lstore(slot[i]);
          }
        }
        default -> throw new IrV0.Refused("emitter unknown opcode " + n.opcode());
      }
    }
    return slot[func.root()];
  }

  /**
   * Materializes the value of one operand node on the stack for the
   * forwarded path: a forwarded leaf loads from its home (argument slot
   * / canonical long load), a forwarded intermediate replays its own operands
   * recursively followed by the same single {@code ladd} the reference
   * {@code +#} emitter uses, and anything resident loads its spill slot.
   * A forwarded intermediate whose two operands are both
   * {@code ConstI64} leaves folds to one {@code ldc} of the wrapped sum
   * instead (Wave 43 slice 12): the triple is pure values, and Java
   * {@code long} {@code +} wraps exactly like {@code ladd}, so the
   * folded constant is identical. An intermediate with one
   * {@code ConstI64} {@code 0} operand materializes just its other
   * operand instead (Wave 43 slice 14): {@code 0} is the additive
   * identity, so the {@code ldc 0}/{@code ladd} pair is dead for every
   * {@code long} including wraparound boundaries. An intermediate of a
   * {@code ConstI64} over a single-use non-root forwarded intermediate
   * carrying exactly one {@code ConstI64} merges the two constants into
   * one {@code ldc} of the wrapped sum instead (Wave 43 slice 16):
   * 64-bit {@code +} is associative mod 2^64 exactly like
   * {@code ladd}, so {@code (v + c1) + c2 == v + (c1 + c2)} on either
   * operand side for every {@code long} including wraparound
   * boundaries. Only side-effect-free
   * nodes reach this path, so operand-order materialization preserves
   * semantics; recursion depth is bounded by the validated function
   * size.
   */
  private static void emitValue(CodeBuilder cb, IrV0.IrFunc func, int[] slot,
      boolean[] forwarded, int argumentWordSlot, int id) {
    if (!forwarded[id]) {
      cb.lload(slot[id]);
      return;
    }
    IrV0.Node n = func.nodes().get(id);
    switch (n.opcode()) {
      case IrV0.OP_PARAM -> cb.lload(argumentWordSlot);
      case IrV0.OP_CONST_I64 -> ldcLong(cb, n.imm());
      case IrV0.OP_PRIM_ADD_INT -> {
        int[] ops = n.operands();
        IrV0.Node lhs = func.nodes().get(ops[0]);
        IrV0.Node rhs = func.nodes().get(ops[1]);
        if (lhs.opcode() == IrV0.OP_CONST_I64
            && rhs.opcode() == IrV0.OP_CONST_I64) {
          ldcLong(cb, lhs.imm() + rhs.imm());
          return;
        }
        int surviving = identityOther(func, ops);
        if (surviving >= 0) {
          emitValue(cb, func, slot, forwarded, argumentWordSlot, surviving);
          return;
        }
        long[] merged = {0L};
        int mergedFrom = mergeOther(func, forwarded, ops, merged);
        if (mergedFrom >= 0) {
          emitValue(cb, func, slot, forwarded, argumentWordSlot, mergedFrom);
          ldcLong(cb, merged[0]);
          cb.ladd();
          return;
        }
        emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[0]);
        emitValue(cb, func, slot, forwarded, argumentWordSlot, ops[1]);
        cb.ladd();
      }
      default -> throw new IrV0.Refused("emitter unknown opcode " + n.opcode());
    }
  }

  /**
   * Returns the surviving operand of an additive-identity add (Wave 43
   * slice 14): when exactly the shape {@code x + 0} or {@code 0 + x}
   * holds -- one operand a {@code ConstI64} with immediate {@code 0},
   * the identity element of the 64-bit model -- the result is the other
   * operand's node id; otherwise {@code -1}. The dispatch tests the
   * operand opcode plus the identity {@code 0} only: no workload names
   * or constants participate. The caller
   * checks the const+const fold first, so a {@code 0 + 0} add folds to
   * one {@code ldc} there and never reaches this helper with both
   * operands constant-zero... except at a resident definition site,
   * where returning either operand's id still folds to the same single
   * {@code ldc 0} plus the terminal store.
   */
  private static int identityOther(IrV0.IrFunc func, int[] ops) {
    IrV0.Node lhs = func.nodes().get(ops[0]);
    IrV0.Node rhs = func.nodes().get(ops[1]);
    if (lhs.opcode() == IrV0.OP_CONST_I64 && lhs.imm() == 0L) {
      return ops[1];
    }
    if (rhs.opcode() == IrV0.OP_CONST_I64 && rhs.imm() == 0L) {
      return ops[0];
    }
    return -1;
  }

  /**
   * Returns the surviving operand of a chained-constant add (Wave 43
   * slice 16): when exactly the shape {@code m + c2} or {@code c2 + m}
   * holds -- one operand a {@code ConstI64} {@code c2} and the other a
   * single-use non-root forwarded {@code PrimAddInt} {@code m} carrying
   * exactly one {@code ConstI64} operand {@code c1} (the other operand
   * the survivor {@code v}) -- the result is the survivor {@code v}'s
   * node id and {@code merged[0]} is the wrapped sum {@code c1 + c2};
   * otherwise {@code -1} and {@code merged[0]} is untouched. The
   * dispatch tests operand opcodes and the forwarded bit only and sums
   * whatever constants are there: no workload names or constants
   * participate, and no specific immediate is compared. The caller
   * checks the const+const fold first (a both-constant inner still
   * folds to one {@code ldc} there and never reaches this helper as
   * the inner add) and the identity fold second (where both apply
   * they agree on the same minimal bytes). The survivor id is always
   * a strict transitive operand of the outer add, so the caller's
   * {@code emitValue} recursion strictly descends and stays bounded by
   * the validated function size; the survivor may itself be a
   * forwarded chained add, so a longer left-nested chain collapses
   * pairwise one level per nesting.
   */
  private static int mergeOther(IrV0.IrFunc func, boolean[] forwarded,
      int[] ops, long[] merged) {
    for (int side = 0; side < 2; side++) {
      int inner = ops[side];
      int outer = ops[1 - side];
      if (func.nodes().get(outer).opcode() != IrV0.OP_CONST_I64) {
        continue;
      }
      if (!forwarded[inner]) {
        continue;
      }
      IrV0.Node m = func.nodes().get(inner);
      if (m.opcode() != IrV0.OP_PRIM_ADD_INT) {
        continue;
      }
      int[] inOps = m.operands();
      IrV0.Node lhs = func.nodes().get(inOps[0]);
      IrV0.Node rhs = func.nodes().get(inOps[1]);
      boolean lhsConst = lhs.opcode() == IrV0.OP_CONST_I64;
      boolean rhsConst = rhs.opcode() == IrV0.OP_CONST_I64;
      if (lhsConst == rhsConst) {
        continue;
      }
      merged[0] = (lhsConst ? lhs.imm() : rhs.imm())
          + func.nodes().get(outer).imm();
      return lhsConst ? inOps[1] : inOps[0];
    }
    return -1;
  }

  /**
   * Canonical long-constant load (Wave 43 slice 20): {@code 0L} emits
   * the single-byte {@code lconst_0}; every other value emits the
   * reference {@code ldc2_w}. {@code CodeBuilder.ldc(long)} always
   * emits {@code ldc2_w} (three bytes plus a constant-pool
   * {@code Long} entry, verified by disassembly), so the bare call
   * is dead density exactly for the all-zero long. The dispatch
   * compares only the immediate against {@code 0L}: no program,
   * symbol, or posture names participate, and the pushed value
   * is identical for every program, including wraparound folds that
   * compute to zero ({@code 5 + -5}, {@code MIN + MIN}).
   */
  private static void ldcLong(CodeBuilder cb, long v) {
    if (v == 0L) {
      cb.lconst_0();
    } else {
      cb.ldc(v);
    }
  }

  /**
   * Replays {@code func} through a fresh {@link IrV0.Builder} in index
   * order, so every builder refusal (R3/R5/R6/R7/R8/R9/R11/R13) still binds
   * on the emitter paths even though the record constructor is public. The
   * single-method shape additionally requires at most one param (index 0,
   * the method argument); anything else, an unknown opcode, or a function
   * mismatch after the rebuild is refused with {@link IrV0.Refused}.
   */
  private static void validate(IrV0.IrFunc func) {
    // Replay through the builder: re-enforces every builder refusal on
    // this path (the record constructor alone cannot be trusted).
    IrV0.Builder check = new IrV0.Builder();
    int params = 0;
    for (IrV0.Node n : func.nodes()) {
      if (n == null) {
        throw new IrV0.Refused("emitter null node");
      }
      switch (n.opcode()) {
        case IrV0.OP_PARAM -> {
          if (n.imm() != (long) (int) n.imm()) {
            throw new IrV0.Refused("emitter param index out of int range");
          }
          check.param((int) n.imm());
          params++;
        }
        case IrV0.OP_CONST_I64 -> check.constI64(n.imm());
        case IrV0.OP_PRIM_ADD_INT -> {
          int[] ops = n.operands();
          if (ops.length != 2) {
            throw new IrV0.Refused("emitter PrimAddInt needs 2 operands");
          }
          check.primAddInt(ops[0], ops[1]);
        }
        default -> throw new IrV0.Refused("emitter unknown opcode " + n.opcode());
      }
    }
    IrV0.IrFunc validated = check.finish(func.name(), func.root());
    if (!validated.equals(func)) {
      throw new IrV0.Refused("emitter function mismatch after rebuild");
    }
    if (params > 1) {
      throw new IrV0.Refused(
          "emitter (long)->long body takes at most one param, got " + params);
    }
  }

  /**
   * Builds one class (owner {@code owner}) holding a single
   * {@code public static (long) -> long} method {@code methodName} whose
   * body is {@link #emitBody}. The method name must satisfy the T1 name
   * grammar (1..64 chars, {@code [A-Za-z_$][A-Za-z0-9_$]*}).
   */
  public static byte[] emitClass(IrV0.IrFunc func, ClassDesc owner, String methodName) {
    if (owner == null) {
      throw new IrV0.Refused("emitter null class owner");
    }
    checkMethodName(methodName);
    MethodTypeDesc mt =
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
    return ClassFile.of().build(owner,
        clb -> clb.withMethodBody(methodName, mt,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> emitBody(cb, func)));
  }

  /**
   * Builds one runnable class (owner {@code owner}): the worker method
   * {@code op} plus {@code public static void main(String[])} printing
   * {@code op(41L)} (the plusOne demonstration constant). This is the
   * observable composition of a natively lowered worker through the
   * retained API writer; production admission still uses the validated
   * reference route.
   */
  public static byte[] emitProgram(IrV0.IrFunc func, ClassDesc owner) {
    if (owner == null) {
      throw new IrV0.Refused("emitter null class owner");
    }
    MethodTypeDesc mt =
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
    return ClassFile.of().build(owner, clb -> {
      clb.withMethodBody("op", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> emitBody(cb, func));
      clb.withMethodBody("main",
          MethodTypeDesc.of(ConstantDescs.CD_void,
              ConstantDescs.CD_String.arrayType()),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            cb.getstatic(ClassDesc.of("java.lang.System"), "out",
                ClassDesc.of("java.io.PrintStream"));
            ldcLong(cb, 41L);
            cb.invokestatic(owner, "op", mt);
            cb.invokevirtual(ClassDesc.of("java.io.PrintStream"), "println",
                MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_long));
            cb.return_();
          });
    });
  }

  private static void checkMethodName(String name) {
    if (name == null || name.isEmpty() || name.length() > 64) {
      throw new IrV0.Refused("emitter bad method name");
    }
    if (!isNameStart(name.charAt(0))) {
      throw new IrV0.Refused("emitter bad method name `" + name + "`");
    }
    for (int i = 1; i < name.length(); i++) {
      char c = name.charAt(i);
      if (!isNameStart(c) && !(c >= '0' && c <= '9')) {
        throw new IrV0.Refused("emitter bad method name `" + name + "`");
      }
    }
  }

  private static boolean isNameStart(char c) {
    return c >= 'A' && c <= 'Z'
        || c >= 'a' && c <= 'z'
        || c == '_' || c == '$';
  }
}
