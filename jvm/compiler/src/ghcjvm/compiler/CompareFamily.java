// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;
import java.util.function.BiConsumer;

/**
 * The {@code compare} family (perf-parity-100pct, B2 slice): compact signed
 * {@code Int#}-lane comparison and zero/nonzero select emission shared by the
 * scalar integer primops.
 *
 * <p>Semantics (pinned GHC behaviour, preserved bit-for-bit by every emitter
 * here): comparisons observe signed 64-bit order and yield an {@code Int#}
 * {@code 0#}/{@code 1#}. The order probe is {@code lcmp}, never {@code lsub}:
 * subtracting two signed wraps ({@code Long.MIN_VALUE - 1} overflows) while
 * {@code lcmp} cannot, so a subtract-then-branch sequence would misorder the
 * {@code MIN_VALUE}/{@code MAX_VALUE} edges.
 *
 * <p>Compactness (C2/Graal inline-budget discipline, {@code FreqInlineSize}
 * {@code 325B}): the compare shape is the minimal branch pair (one
 * conditional plus the join {@code goto}, no helper call, no boxing); the
 * zero/nonzero select is branch-free ALU ({@code dup}/{@code ineg}/
 * {@code ior}/{@code iushr}/{@code i2l}) so tiny scalar workers carry no
 * branch at all. The six {@code Int#} relation rows are registered through
 * {@link IntFamily} (which re-exports {@link #emitters()}) because
 * {@code Primops} looks the int lane up from {@code IntFamily}; there is a
 * single owning map, no duplicate registration.
 */
public final class CompareFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "compare";
  }

  // B3 allocation hoist: see ArrayFamily.NO_HANDLERS (one static per empty
  // registry; the dispatch fill and S3 gates query these per instantiation).
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /*
   * Note [B3 Indexed Compare Rows]
   *
   * <p>The six signed {@code Int#} relations differ only in the taken
   * branch, so one row array drives all six registrations through the
   * shared {@link #signed} shape (single shape instance per row, zero
   * per-emission decision cost beyond the map the dispatcher already
   * pays). The rows live in a plain array with an indexed loop: no
   * {@code List.of} wrapper and no iterator allocation at class-init.
   * The same array backs {@link #compareEmitters}, so sibling families
   * share the owning map without a throwaway {@code new CompareFamily()}
   * per class-init.
   */
  private record CmpRow(String name, BiConsumer<CodeBuilder, Label> branch) {}

  /** B3: row array (see Note [B3 Indexed Compare Rows]). */
  private static final CmpRow[] CMP_ROWS = {
      new CmpRow("==#", CodeBuilder::ifeq),
      new CmpRow("/=#", CodeBuilder::ifne),
      new CmpRow("<#", CodeBuilder::iflt),
      new CmpRow("<=#", CodeBuilder::ifle),
      new CmpRow(">#", CodeBuilder::ifgt),
      new CmpRow(">=#", CodeBuilder::ifge)};

  /**
   * B3 cold arity-refusal builder shared by all six rows (the {@code
   * ArrayFamily} precedent): the {@code checked} guard keeps only the
   * length tests plus the throw on the hot path; the message concat and
   * the {@code IllegalArgumentException} construction live here so every
   * hot entry stays well under the C2 {@code FreqInlineSize} (325 B)
   * budget. Previously a short slot array surfaced as the JVM's own
   * bounds refusal; valid arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "compare " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Cold null-slot refusal: fail closed before any emission, with the op named. */
  private static IllegalArgumentException refuseNull(String op) {
    return new IllegalArgumentException(
        "compare " + op + " emitter null slot: refusing null builder or slot array");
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
        "compare " + op + " emitter slot index out of bounds: "
            + lane + " " + position
            + " saw " + slot + ", want [0, 65535]");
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
          "compare " + op + " emitter body must not be null");
    }
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNull(op);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [W191-02 Signed compare rows and slot gates]
   *
   * <p>All six rows observe signed 64-bit order via {@code lcmp} (never a
   * subtract-then-branch: {@code Long.MIN_VALUE - 1} wraps, while {@code
   * lcmp} cannot) and yield an {@code Int#} {@code 0#}/{@code 1#}, so every
   * row takes two word-lane arg slots and one word-lane result slot —
   * {@code Spec(2, 1)} with {@code [INT, INT] -> [INT]}. Unsigned order
   * ({@code Long.compareUnsigned}) is selected only by the sized {@code
   * Word64#} relations through {@code EmitterSupport.order}; registering
   * an unsigned row here would silently flip the {@code MIN_VALUE} edges,
   * so this family stays signed-only. Every row is wrapped in {@code
   * checked(op, 2, 1)} (the {@code ArrayFamily} precedent): off-arity
   * arrays refuse with an {@code IllegalArgumentException} naming the op
   * and the saw/want shapes instead of the JVM's own bounds refusal, while
   * valid arities emit byte-identical code.
   */
  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>(16);
    // Int#. NaN-free signed lane: lcmp order, 0#/1# results.
    for (int i = 0; i < CMP_ROWS.length; i++) {
      CmpRow row = CMP_ROWS[i];
      out.put(row.name(), checked(row.name(), 2, 1, signed(row.branch())));
    }
    return Map.copyOf(out);
  }

  /**
   * B3: the owning compare map without instantiating the family (see Note
   * [B3 Indexed Compare Rows]). {@link IntFamily} re-exports these rows;
   * sharing the map instance skips one throwaway allocation per use.
   */
  static Map<String, Primops.Emitter> compareEmitters() {
    return EMITTERS;
  }

  /**
   * A signed {@code Int#} comparison yielding {@code 1} when {@code branch}
   * jumps and {@code 0} otherwise. The load is {@code lload}/{@code lload}/
   * {@code lcmp}: overflow-free order over the full signed range, including
   * {@code Long.MIN_VALUE} against {@code Long.MAX_VALUE}. A null branch
   * refuses at wiring time instead of trapping at the first emission.
   */
  public static Primops.Emitter signed(BiConsumer<CodeBuilder, Label> branch) {
    if (branch == null) {
      throw new IllegalArgumentException("compare signed emitter branch must not be null");
    }
    return EmitterSupport.compare((cb, a) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.lcmp();
    }, branch);
  }

  /** Cold refusal for a bogus signed relation name (see {@link #refuseArity}). */
  private static IllegalArgumentException refuseCmp(String op) {
    return new IllegalArgumentException(
        "compare not a signed comparison op: " + op);
  }

  /** Branchless nonzero of the stack-top cmp int (see {@link #selectNonzero}). */
  private static void selectNonzeroInt(CodeBuilder cb) {
    cb.dup();
    cb.ineg();
    cb.ior();
    cb.bipush(31);
    cb.iushr();
  }

  /**
   * W282-s2b branchless signed compare-select: consume an {@code lcmp}
   * result (-1/0/1) on the stack, push the {@code Int#} 0/1 for the named
   * relation with ALU only -- no branch labels over pushed constants, no
   * stored flag word, no boxed Bool. Formulas mirror
   * {@link #selectNonzero}: eq {@code 1^nonzero(c)}, ne {@code nonzero(c)},
   * lt {@code c>>>31}, le {@code nonzero(c-1)}, gt {@code 1^nonzero(c-1)},
   * ge {@code 1^(c>>>31)}; each is exact on {-1,0,1} and overflow-free
   * because the probe is {@code lcmp}, never a subtract of the operands.
   * Name and builder are validated before any emission.
   */
  public static void selectCmp(CodeBuilder cb, String name) {
    if (cb == null) {
      throw new IllegalArgumentException("compare selectCmp builder must not be null");
    }
    switch (name) {
      case "==#" -> { selectNonzeroInt(cb); cb.iconst_1(); cb.ixor(); }
      case "/=#" -> selectNonzeroInt(cb);
      case "<#" -> { cb.bipush(31); cb.iushr(); }
      case "<=#" -> { cb.iconst_1(); cb.isub(); selectNonzeroInt(cb); }
      case ">#" -> { cb.iconst_1(); cb.isub(); selectNonzeroInt(cb); cb.iconst_1(); cb.ixor(); }
      case ">=#" -> { cb.bipush(31); cb.iushr(); cb.iconst_1(); cb.ixor(); }
      default -> throw refuseCmp(name);
    }
  }

  /**
   * W282-s2b fused signed compare-branch (dual target): {@code lload}/
   * {@code lload}/{@code lcmp} plus the matching conditional jump straight
   * to {@code isTrue}/{@code isFalse} -- the Int# twin of
   * {@code FloatLaneLowering.emitFpCmpBranches}. A {@code case} scrutinee
   * needs neither the materialized 0/1 word of {@link #signed} nor a
   * {@code tagToEnum#} Bool allocation (the fannkuch-redux loop-test
   * shape). Name, slots, builder and labels are validated before any
   * emission, so bogus shapes refuse fail-closed.
   */
  public static void emitSignedCmpBranches(CodeBuilder cb, String name, int argA,
      int argB, Label isTrue, Label isFalse) {
    if (argA < 0 || argA > MAX_LOCAL) {
      throw refuseSlot("emitSignedCmpBranches", "arg", 0, argA);
    }
    if (argB < 0 || argB > MAX_LOCAL) {
      throw refuseSlot("emitSignedCmpBranches", "arg", 1, argB);
    }
    if (cb == null) {
      throw new IllegalArgumentException(
          "compare emitSignedCmpBranches builder must not be null");
    }
    if (isTrue == null || isFalse == null) {
      throw new IllegalArgumentException(
          "compare emitSignedCmpBranches labels must not be null");
    }
    switch (name) {
      case "==#" -> { signedCmp(cb, argA, argB); cb.ifeq(isTrue); }
      case "/=#" -> { signedCmp(cb, argA, argB); cb.ifne(isTrue); }
      case "<#" -> { signedCmp(cb, argA, argB); cb.iflt(isTrue); }
      case "<=#" -> { signedCmp(cb, argA, argB); cb.ifle(isTrue); }
      case ">#" -> { signedCmp(cb, argA, argB); cb.ifgt(isTrue); }
      case ">=#" -> { signedCmp(cb, argA, argB); cb.ifge(isTrue); }
      default -> throw refuseCmp(name);
    }
    cb.goto_(isFalse);
  }

  /** Cold name gate so fused signed sequences refuse before any emission. */
  private static void checkCmpName(String name) {
    switch (name) {
      case "==#", "/=#", "<#", "<=#", ">#", ">=#" -> { }
      default -> throw refuseCmp(name);
    }
  }

  /**
   * W288 fused signed compare-select by slots: {@code lload}/{@code lload}/
   * {@code lcmp} plus {@link #selectCmp}, leaving the {@code Int#} 0/1 as a
   * {@code long} on the stack -- no result store/reload round trip and no
   * branch-over-constant hop for a following {@code case} scrutinee that
   * consumes the flag as a word. Slot form of {@code selectCmp} (which
   * expects the {@code lcmp} int already stacked); name, slots and builder
   * are validated before any emission, so bogus shapes refuse fail-closed.
   */
  public static void emitSignedCmpSelect(CodeBuilder cb, String name, int argA, int argB) {
    checkCmpName(name);
    if (argA < 0 || argA > MAX_LOCAL) {
      throw refuseSlot("emitSignedCmpSelect", "arg", 0, argA);
    }
    if (argB < 0 || argB > MAX_LOCAL) {
      throw refuseSlot("emitSignedCmpSelect", "arg", 1, argB);
    }
    if (cb == null) {
      throw new IllegalArgumentException(
          "compare emitSignedCmpSelect builder must not be null");
    }
    signedCmp(cb, argA, argB);
    selectCmp(cb, name);
    cb.i2l();
  }

  /** Load two word slots and {@code lcmp}: overflow-free signed order. */
  private static void signedCmp(CodeBuilder cb, int argA, int argB) {
    cb.lload(argA);
    cb.lload(argB);
    cb.lcmp();
  }

  /**
   * Branchless zero/nonzero select for an {@code lcmp} result already on the
   * stack: leaves {@code 0L} when the comparison was equal and {@code 1L}
   * otherwise, with no branch and no helper call.
   *
   * <p>Correctness: {@code lcmp} yields only {@code -1}, {@code 0} or
   * {@code 1}, and for those inputs {@code (c | -c) >>> 31} is {@code 0} iff
   * {@code c == 0} ({@code 0} stays {@code 0}; {@code 1 | -1} and
   * {@code -1 | 1} are both {@code -1}, unsigned-shifted to {@code 1}).
   * Consumes the stack-top int, pushes the long select result. A null builder
   * refuses instead of trapping on the first stack operation.
   */
  public static void selectNonzero(CodeBuilder cb) {
    if (cb == null) {
      throw new IllegalArgumentException("compare selectNonzero builder must not be null");
    }
    cb.dup();
    cb.ineg();
    cb.ior();
    cb.bipush(31);
    cb.iushr();
    cb.i2l();
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
