// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.Arrays;
import java.util.EnumMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;

/**
 * The JSTG v2 model the compiler works on (docs/spec/JSTG-V2.md).
 *
 * <p>Immutable records. {@link Reader} builds them and refuses any shape the
 * spec does not allow; later passes may assume the shapes hold. Spec-carried
 * fields this compiler does not yet code-generate (vec count/element, foreign
 * metadata, primcall unit, label/rubbish, con ticks) are still read into the
 * model so {@link Admission} can refuse per binding (ADR 0012 §8; FE-2).
 */
public final class Jstg {
  private Jstg() {}

  /** An identity (spec section 3). {@code key} is its canonical rendering. */
  public record Ident(String key, String entity, String unit, String module, String ns, String name, String parent, int ord) {
    public boolean isLocal() {
      return module == null;
    }

    public boolean isInternalTop() {
      return module != null && ord >= 0;
    }

    /** A person-readable form for diagnostics. */
    public String pretty() {
      String base = module == null ? name : module + "." + name;
      return ord >= 0 ? base + "#" + ord : base;
    }

    @Override
    public String toString() {
      return pretty();
    }
  }

  /**
   * Representations (spec section 8). Scalars are interned constants; a
   * {@code vec:N:E} keeps count and element (FE-2). {@link #VOID} is the
   * zero-width {@code State#} lane for Spec (W0.8); JSTG may still use empty
   * binder reps for the same meaning.
   */
  public static final class Rep {
    public enum Kind {
      LIFTED, UNLIFTED, BOXED, INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64, ADDR, FLOAT, DOUBLE, VEC,
      /** Zero-width {@code State#} / void lane (W0.8 Spec). */
      VOID
    }

    public static final Rep LIFTED = scalar(Kind.LIFTED);
    public static final Rep UNLIFTED = scalar(Kind.UNLIFTED);
    public static final Rep BOXED = scalar(Kind.BOXED);
    public static final Rep INT = scalar(Kind.INT);
    public static final Rep INT8 = scalar(Kind.INT8);
    public static final Rep INT16 = scalar(Kind.INT16);
    public static final Rep INT32 = scalar(Kind.INT32);
    public static final Rep INT64 = scalar(Kind.INT64);
    public static final Rep WORD = scalar(Kind.WORD);
    public static final Rep WORD8 = scalar(Kind.WORD8);
    public static final Rep WORD16 = scalar(Kind.WORD16);
    public static final Rep WORD32 = scalar(Kind.WORD32);
    public static final Rep WORD64 = scalar(Kind.WORD64);
    public static final Rep ADDR = scalar(Kind.ADDR);
    public static final Rep FLOAT = scalar(Kind.FLOAT);
    public static final Rep DOUBLE = scalar(Kind.DOUBLE);
    /** Zero-width {@code State#} / void lane (W0.8 Spec). */
    public static final Rep VOID = scalar(Kind.VOID);

    private final Kind kind;
    private final int vecCount;
    private final String vecElement;

    private Rep(Kind kind, int vecCount, String vecElement) {
      this.kind = kind;
      this.vecCount = vecCount;
      this.vecElement = vecElement;
    }

    private static Rep scalar(Kind kind) {
      return new Rep(kind, 0, null);
    }

    public static Rep vec(int count, String element) {
      return new Rep(Kind.VEC, count, element);
    }

    /** Scalar from a lowercase type name (numbers, floats). */
    public static Rep scalarNamed(String lower) {
      return switch (lower) {
        case "lifted" -> LIFTED;
        case "unlifted" -> UNLIFTED;
        case "boxed" -> BOXED;
        case "int" -> INT;
        case "int8" -> INT8;
        case "int16" -> INT16;
        case "int32" -> INT32;
        case "int64" -> INT64;
        case "word" -> WORD;
        case "word8" -> WORD8;
        case "word16" -> WORD16;
        case "word32" -> WORD32;
        case "word64" -> WORD64;
        case "addr" -> ADDR;
        case "float" -> FLOAT;
        case "double" -> DOUBLE;
        case "void" -> VOID;
        default -> throw new IllegalArgumentException("not a scalar representation: " + lower);
      };
    }

    public Kind kind() {
      return kind;
    }

    public int vecCount() {
      return vecCount;
    }

    public String vecElement() {
      return vecElement;
    }

    public boolean isRef() {
      // Addr# is a pointer. H0 carries static bytes as an Addr object, so the
      // lane is a reference (the linker uses REP_REF for "addr" as well).
      // F-VEC-REF-001: one object reference per vector operand/result.
      return kind == Kind.LIFTED || kind == Kind.UNLIFTED || kind == Kind.BOXED || kind == Kind.ADDR
          || kind == Kind.VEC;
    }

    /** True for zero-width positions omitted from emitter slot arrays. */
    public boolean isVoid() {
      return kind == Kind.VOID;
    }

    /**
     * Manifest / diagnostic name. Scalars are the enum name (callers
     * lower-case); vec is the full {@code vec:N:E} spelling.
     */
    public String name() {
      if (kind == Kind.VEC) {
        return "vec:" + vecCount + ":" + vecElement;
      }
      return kind.name();
    }

    /**
     * B3: lowercase scalar names, computed once. `Kind.name()` allocates a
     * fresh String per call and `toLowerCase` another; the mapping is fixed.
     */
    private static final Map<Kind, String> LOWER = lowerNames();

    private static Map<Kind, String> lowerNames() {
      Map<Kind, String> m = new EnumMap<>(Kind.class);
      for (Kind k : Kind.values()) {
        m.put(k, k == Kind.VEC ? "vec" : k.name().toLowerCase(Locale.ROOT));
      }
      return Map.copyOf(m);
    }

    /** Lowercase form for refusal text (scalars and the word {@code vec}). */
    public String diagnosticName() {
      return LOWER.get(kind);
    }

    @Override
    public boolean equals(Object o) {
      if (this == o) {
        return true;
      }
      if (!(o instanceof Rep other)) {
        return false;
      }
      return kind == other.kind && vecCount == other.vecCount && Objects.equals(vecElement, other.vecElement);
    }

    @Override
    public int hashCode() {
      return Objects.hash(kind, vecCount, vecElement);
    }

    @Override
    public String toString() {
      return kind == Kind.VEC ? name() : LOWER.get(kind);
    }
  }

  public record Binder(Ident id, List<Rep> reps, boolean exported) {}

  // ------------------------------------------------------------ bindings

  public sealed interface Item permits BindGroup, StringItem {}

  public record BindGroup(boolean rec, List<Bind> binds) implements Item {}

  public record StringItem(Binder binder, byte[] bytes) implements Item {
    /**
     * Value equality: the default record equality would compare the byte
     * array by identity, so a {@link Reader} round-trip of the same
     * document would never compare equal.
     */
    @Override
    public boolean equals(Object o) {
      return o instanceof StringItem s
          && Objects.equals(binder, s.binder()) && Arrays.equals(bytes, s.bytes());
    }

    @Override
    public int hashCode() {
      return 31 * Objects.hashCode(binder) + Arrays.hashCode(bytes);
    }
  }

  public record Bind(Binder binder, Rhs rhs) {}

  public sealed interface Rhs permits Closure, ConRhs {}

  /** {@code typeReps} is the result type's representation (spec V5.3), or null when the document gives none. {@code deadEnd} is the Revision 3 dead-end claim (spec V6.4'), false when the document carries no key. */
  public record Closure(String update, String ccs, List<Ident> free, List<Binder> args, Expr body, List<Rep> typeReps, boolean deadEnd) implements Rhs {
    /**
     * Wave 22A (ISO-03): true for GHC's demand/cardinality {@code
     * "single-entry"} marker on a 0-argument closure (a thunk). The marker
     * alone authorizes nothing: {@link SingleEntryThunkLowering} must
     * additionally prove local non-recursive single-use with no heap
     * escape and no multi-shot continuation capture before the compiler
     * may drop the update frame.
     */
    public boolean isSingleEntryThunk() {
      return args.isEmpty() && "single-entry".equals(update);
    }
  }

  /**
   * Constructor RHS. {@code ticks} is empty when absent; otherwise the non-empty
   * kinds array from the document (spec V5.4; feature {@code ticks}).
   */
  public record ConRhs(String ccs, Ident con, List<Arg> args, List<String> ticks) implements Rhs {}

  // --------------------------------------------------------- expressions

  public sealed interface Expr permits App, LitE, ConE, OpE, CaseE, LetE, TickE {}

  public record App(Ident fun, List<Arg> args) implements Expr {}

  public record LitE(Lit lit) implements Expr {}

  public record ConE(Ident con, List<Arg> args, List<List<Rep>> argReps) implements Expr {}

  /**
   * An operation expression (spec section 6). {@code resultTycon} is the
   * {@code result_tycon} identity (spec V6.6, Revision 2): non-null exactly
   * on {@code tagToEnum#} sites, naming the result type constructor the tag
   * resolves through; null on every other operation.
   */
  public record OpE(Op op, List<Arg> args, List<Rep> resultReps, Ident resultTycon) implements Expr {}

  public record CaseE(Expr scrut, Binder binder, AltType altType, List<Alt> alts) implements Expr {}

  public record LetE(boolean noEscape, boolean rec, List<Bind> binds, Expr body) implements Expr {}

  public record TickE(String tick, Expr body) implements Expr {}

  public sealed interface Arg permits VarArg, LitArg {}

  public record VarArg(Ident id) implements Arg {}

  public record LitArg(Lit lit) implements Arg {}

  /**
   * A literal (spec section 7). {@code kind} is the {@code l} field. For
   * {@code number}, {@code type} and {@code value}; for {@code char}, {@code
   * value}; for {@code float} and {@code double}, {@code bits}; for {@code
   * string}, {@code bytes}; for {@code rubbish}, {@code rubbishReps}; for
   * {@code label}, {@code labelName} and {@code labelWhat}.
   */
  public record Lit(
      String kind,
      String type,
      String value,
      String bits,
      byte[] bytes,
      List<Rep> rubbishReps,
      String labelName,
      String labelWhat) {
    /**
     * Value equality: the default record equality would compare the byte
     * array by identity, so a {@link Reader} round-trip of the same
     * document would never compare equal.
     */
    @Override
    public boolean equals(Object o) {
      return o instanceof Lit l
          && Objects.equals(kind, l.kind())
          && Objects.equals(type, l.type())
          && Objects.equals(value, l.value())
          && Objects.equals(bits, l.bits())
          && Arrays.equals(bytes, l.bytes())
          && Objects.equals(rubbishReps, l.rubbishReps())
          && Objects.equals(labelName, l.labelName())
          && Objects.equals(labelWhat, l.labelWhat());
    }

    @Override
    public int hashCode() {
      int h = Objects.hashCode(kind);
      h = 31 * h + Objects.hashCode(type);
      h = 31 * h + Objects.hashCode(value);
      h = 31 * h + Objects.hashCode(bits);
      h = 31 * h + Arrays.hashCode(bytes);
      h = 31 * h + Objects.hashCode(rubbishReps);
      h = 31 * h + Objects.hashCode(labelName);
      h = 31 * h + Objects.hashCode(labelWhat);
      return h;
    }
  }

  /**
   * An operation: {@code k} is primop, primcall or foreign. For primop,
   * {@code name} is the primop; for primcall/foreign, {@code name} is the
   * label (or {@code <dynamic>}). Primcall carries {@code unit}; foreign
   * carries {@code conv}, {@code safety}, {@code target}, and optionally
   * {@code isFunction}.
   */
  public record Op(
      String k,
      String name,
      String unit,
      String conv,
      String safety,
      String target,
      Boolean isFunction) {}

  /** {@code t} is poly, multi, alg or prim. */
  public record AltType(String t, int arity, Ident tycon, Rep rep) {}

  /** {@code c} is default, data or lit. */
  public record Alt(String c, Ident con, Lit lit, List<Binder> binders, Expr rhs) {}

  // --------------------------------------------------------------- tables

  public record Constructor(Ident id, Ident tycon, int tag, int repArity, List<Rep> fieldReps, String unboxed) {}

  public record TyConEntry(Ident id, List<Ident> constructors, List<Integer> tags) {}

  /** {@code deadEnd} is the Revision 3 dead-end claim (spec V6.4'), false when the document carries no key. */
  public record External(Ident id, int arity, String lf, String details, List<Rep> reps, boolean deadEnd) {}

  /**
   * W17-1 (Revision 4): normalized 2.3-draft optimization facts for one
   * binds[] entry. Every field is optional in the document; null means the
   * key was omitted and the consumer must use the sound conservative
   * fallback (no elision, no direct-link change). {@code tagSig} is one of
   * {@code unknown}, {@code whnf}, {@code con_tag_1}..{@code con_tag_8};
   * {@code oneShot} parallels the closure argument list; {@code strictness}
   * holds {@code S}/{@code L}/{@code A} per closure argument; {@code cpr} is
   * {@code none} or {@code flat_con}.
   */
  public record OptFacts(String tagSig, List<Boolean> oneShot, List<String> strictness, String cpr) {
    /** True when the bound value is provably already evaluated (WHNF). */
    public boolean whnf() {
      return "whnf".equals(tagSig);
    }

    /** Canonical empty facts: every key omitted. */
    public static OptFacts none() {
      return new OptFacts(null, null, null, null);
    }
  }

  /** One module document. Table maps are keyed by identity key. */
  public record Doc(
      String unit,
      String module,
      List<String> requires,
      List<Item> bindings,
      Map<String, Constructor> constructors,
      Map<String, TyConEntry> tycons,
      Map<String, External> externals,
      Interface iface) {}

  /**
   * The module's ABI hash and, by module name, the hash of each directly imported
   * module of the same unit that it was compiled against (spec V2.7).
   */
  public record Interface(String hash, Map<String, String> imports) {}
}
