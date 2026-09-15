// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.List;
import java.util.Map;

/**
 * The JSTG v2 model the compiler works on (docs/spec/JSTG-V2.md).
 *
 * <p>Immutable records. {@link Reader} builds them and refuses any shape the
 * spec does not allow; later passes may assume the shapes hold.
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

  /** Representations (spec section 8). {@code VEC} stands for every vec rep. */
  public enum Rep {
    LIFTED, UNLIFTED, BOXED, INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64, ADDR, FLOAT, DOUBLE, VEC;

    public boolean isRef() {
      return this == LIFTED || this == UNLIFTED || this == BOXED;
    }
  }

  public record Binder(Ident id, List<Rep> reps, boolean exported) {}

  // ------------------------------------------------------------ bindings

  public sealed interface Item permits BindGroup, StringItem {}

  public record BindGroup(boolean rec, List<Bind> binds) implements Item {}

  public record StringItem(Binder binder, byte[] bytes) implements Item {}

  public record Bind(Binder binder, Rhs rhs) {}

  public sealed interface Rhs permits Closure, ConRhs {}

  /** {@code typeReps} is the result type's representation (spec V5.3), or null when the document gives none. */
  public record Closure(String update, String ccs, List<Ident> free, List<Binder> args, Expr body, List<Rep> typeReps) implements Rhs {}

  public record ConRhs(String ccs, Ident con, List<Arg> args, boolean ticks) implements Rhs {}

  // --------------------------------------------------------- expressions

  public sealed interface Expr permits App, LitE, ConE, OpE, CaseE, LetE, TickE {}

  public record App(Ident fun, List<Arg> args) implements Expr {}

  public record LitE(Lit lit) implements Expr {}

  public record ConE(Ident con, List<Arg> args, List<List<Rep>> argReps) implements Expr {}

  public record OpE(Op op, List<Arg> args, List<Rep> resultReps) implements Expr {}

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
   * string}, {@code bytes}.
   */
  public record Lit(String kind, String type, String value, String bits, byte[] bytes) {}

  /** An operation: {@code k} is primop, primcall or foreign; {@code name} the primop or label. */
  public record Op(String k, String name) {}

  /** {@code t} is poly, multi, alg or prim. */
  public record AltType(String t, int arity, Ident tycon, Rep rep) {}

  /** {@code c} is default, data or lit. */
  public record Alt(String c, Ident con, Lit lit, List<Binder> binders, Expr rhs) {}

  // --------------------------------------------------------------- tables

  public record Constructor(Ident id, Ident tycon, int tag, int repArity, List<Rep> fieldReps, String unboxed) {}

  public record TyConEntry(Ident id, List<Ident> constructors, List<Integer> tags) {}

  public record External(Ident id, int arity, String lf, String details, List<Rep> reps) {}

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
