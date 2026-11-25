// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * Track E (NoFib {@code < 2.0x} campaign): generalized lowering admission.
 *
 * <p>Proves, over hand-built JSTG modules using only general STG/MSTG
 * properties (mutual-recursion SCCs, unboxed tuples, strict primitive
 * constructor fields — zero benchmark-specific content), that the three
 * worker lowerings admit the generalized shapes:
 *
 * <ul>
 *   <li>Mutually-recursive lifted (lambda-lifted local) SCCs ride bounded
 *   {@code $jvmDirect} workers exactly like mutual top-level SCCs: every
 *   sibling call passes {@code depth - 1} through the shared fuel-quantum /
 *   total-step guards (INV-STACK-004/005), and a purely-internal lifted
 *   cycle still keeps the eager path.</li>
 *   <li>Wide multi-scalar unboxed tuples ride {@code $unboxed} carriers:
 *   {@code (# Double#, Double#, Double# #)}, four-lane word/double mixes,
 *   and {@code (# Double#, a #)}, alongside a state-threaded
 *   zero-width-formal worker (the StateT shape).</li>
 *   <li>Wide strict constructors build inline: a 5-reference node
 *   ({@code R5}) and the {@code $jvmDirect} tree walk over it, plus a
 *   direct {@code fixedShape} assertion for the widened bound.</li>
 * </ul>
 *
 * <p>Every executable leg runs on both the worker linkage and an eager twin
 * compiled under the matching kill switch; outcomes must agree exactly, and
 * the worker class must actually contain the expected siblings (otherwise
 * the agreement would be vacuous).
 */
public final class NofibEGeneralizedAdmissionCheck {

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- JSON builders

  private static Map<String, Object> m(Object... kv) {
    Map<String, Object> out = new TreeMap<>();
    for (int i = 0; i < kv.length; i += 2) {
      out.put((String) kv[i], kv[i + 1]);
    }
    return out;
  }

  private static Map<String, Object> lid(String name, int ord) {
    return m("entity", "binding", "name", name, "ns", "v", "ord", ord);
  }

  private static Map<String, Object> gid(String unit, String module, String name) {
    return m("entity", "binding", "module", module, "name", name, "ns", "v", "unit", unit);
  }

  private static Map<String, Object> conId(String unit, String module, String name) {
    return m("entity", "constructor", "module", module, "name", name, "ns", "d", "unit", unit);
  }

  private static Map<String, Object> tyconId(String unit, String module, String name) {
    return m("entity", "tycon", "module", module, "name", name, "ns", "t", "unit", unit);
  }

  private static Map<String, Object> localBinder(String name, int ord, List<String> reps) {
    return m("id", lid(name, ord), "reps", reps);
  }

  private static Map<String, Object> topBinder(
      String unit, String module, String name, List<String> reps) {
    return m("exported", true, "id", gid(unit, module, name), "reps", reps);
  }

  private static Map<String, Object> varArg(Map<String, Object> id) {
    return m("var", id);
  }

  private static Map<String, Object> litArg(Map<String, Object> lit) {
    return m("lit", lit);
  }

  private static Map<String, Object> numLit(String type, String value) {
    return m("l", "number", "type", type, "value", value);
  }

  private static Map<String, Object> litExpr(Map<String, Object> lit) {
    return m("e", "lit", "lit", lit);
  }

  private static Map<String, Object> app(Map<String, Object> fun, List<Object> args) {
    return m("args", args, "e", "app", "fun", fun);
  }

  private static Map<String, Object> conExpr(Map<String, Object> con, List<Object> args) {
    return m("args", args, "arg_reps", List.of(), "con", con, "e", "con");
  }

  private static Map<String, Object> conRhs(Map<String, Object> con, List<Object> args) {
    return m("args", args, "ccs", "dont-care", "con", con, "kind", "con");
  }

  private static Map<String, Object> opPrim(String name, List<Object> args, List<String> reps) {
    return m("args", args, "e", "op", "op", m("k", "primop", "name", name),
        "result_reps", reps);
  }

  private static Map<String, Object> casePrimRep(Object scrut, Map<String, Object> binder,
      List<Object> alts, String rep) {
    return m("alt_type", m("rep", rep, "t", "prim"), "alts", alts, "binder", binder,
        "e", "case", "scrut", scrut);
  }

  private static Map<String, Object> casePrim(Object scrut, Map<String, Object> binder,
      List<Object> alts) {
    return casePrimRep(scrut, binder, alts, "int");
  }

  private static Map<String, Object> caseAlg(Object scrut, Map<String, Object> binder,
      Map<String, Object> tycon, List<Object> alts) {
    return m("alt_type", m("t", "alg", "tycon", tycon), "alts", alts, "binder", binder,
        "e", "case", "scrut", scrut);
  }

  private static Map<String, Object> caseMulti(Object scrut, List<String> scrutReps, int arity,
      Map<String, Object> tupleCon, List<Object> altBinders, Object rhs) {
    return m("alt_type", m("arity", arity, "t", "multi"), "alts",
        List.of(m("binders", altBinders,
            "con", m("c", "data", "con", tupleCon), "rhs", rhs)),
        "binder", localBinder("zb", 0, scrutReps),
        "e", "case", "scrut", scrut);
  }

  private static Map<String, Object> altDefault(Object rhs) {
    return m("binders", List.of(), "con", m("c", "default"), "rhs", rhs);
  }

  private static Map<String, Object> altLit(Map<String, Object> lit, Object rhs) {
    return m("binders", List.of(), "con", m("c", "lit", "lit", lit), "rhs", rhs);
  }

  private static Map<String, Object> altData(Map<String, Object> con, List<Object> binders,
      Object rhs) {
    return m("binders", binders, "con", m("c", "data", "con", con), "rhs", rhs);
  }

  private static Map<String, Object> letE(boolean rec, List<Object> binds, Object body) {
    return m("binds", binds, "body", body, "e", "let", "rec", rec);
  }

  private static Map<String, Object> closureRhs(
      List<Object> args, Object body, List<String> typeReps) {
    return closureRhsFree(args, body, typeReps, List.of());
  }

  private static Map<String, Object> closureRhsFree(
      List<Object> args, Object body, List<String> typeReps, List<Object> free) {
    return closureRhsUpd("reentrant", args, body, typeReps, free);
  }

  private static Map<String, Object> closureRhsUpd(
      String update, List<Object> args, Object body, List<String> typeReps,
      List<Object> free) {
    return m("args", args, "body", body, "ccs", "dont-care", "free", free,
        "kind", "closure", "type_reps", typeReps, "update", update);
  }

  private static Map<String, Object> bindEntry(Map<String, Object> binder, Object rhs) {
    return m("binder", binder, "rhs", rhs);
  }

  private static Map<String, Object> bindRhs(Map<String, Object> binder, Map<String, Object> rhs) {
    return m("binder", binder, "rhs", rhs);
  }

  private static Map<String, Object> bindItem(List<Object> binds, boolean rec) {
    return m("binds", binds, "kind", "bind", "rec", rec);
  }

  private static Map<String, Object> tupleCtor(
      String unit, String module, String name, int arity, String tycon) {
    return m("id", conId(unit, module, name),
        "rep_arity", arity, "tag", 1,
        "tycon", tyconId(unit, module, tycon),
        "unboxed", "tuple");
  }

  private static Map<String, Object> dataCtor(String unit, String module, String tycon,
      String name, int tag, List<String> fieldReps) {
    return m("field_reps", fieldReps, "id", conId(unit, module, name),
        "rep_arity", fieldReps.size(), "tag", tag,
        "tycon", tyconId(unit, module, tycon));
  }

  private static Map<String, Object> tyconDecl(
      String unit, String module, String name, List<Object> ctors) {
    return m("constructors", ctors, "id", tyconId(unit, module, name));
  }

  private static Map<String, Object> tyconCtor(String unit, String module, String name, int tag) {
    return m("id", conId(unit, module, name), "tag", tag);
  }

  private static Map<String, Object> external(
      String unit, String module, String name, int arity, List<String> formalReps) {
    return m("arity", arity, "details", "other", "id", gid(unit, module, name),
        "lf", "function", "reps", formalReps);
  }

  private static Map<String, Object> importOf(String module) {
    return m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "module", module);
  }

  private static Map<String, Object> voidId() {
    return m("entity", "binding", "module", "GHC.Internal.Prim", "name", "void#", "ns", "v",
        "unit", "ghc-internal");
  }

  private static Map<String, Object> externalVoid() {
    return m("arity", 0, "details", "other", "id", voidId(), "lf", "absent", "reps",
        List.of());
  }

  private static byte[] docBytes(String unit, String module, List<Object> bindings,
      List<Object> externals, List<Object> imports, List<Object> ctors, List<Object> tycons) {
    Map<String, Object> doc = m("bindings", bindings, "constructors", ctors,
        "externals", externals, "format", "jstg",
        "interface", m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", imports),
        "module", m("name", module, "unit", unit),
        "opt", "-O1", "opt_flags", List.of(),
        "producer", m("frontend", "noe-check", "ghc", "9.14"),
        "profile", m("jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64",
            "profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "word_bits", 64),
        "requires", List.of(), "tycons", tycons, "version", "2.0-draft");
    return ghcjvm.rts.Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  // ------------------------------------------------------------- module NEA

  private static final String U = "u";
  private static final String MA = "NEA";
  private static final String T2 = "(#,#)";
  private static final String T3 = "(#,,#)";
  private static final String T4 = "(#,,,#)";
  private static final String TYB5 = "B5T";
  private static final String CB5 = "B5";
  private static final String CL = "L";

  private static Map<String, Object> t2() {
    return conId(U, MA, T2);
  }

  private static Map<String, Object> t3() {
    return conId(U, MA, T3);
  }

  private static Map<String, Object> t4() {
    return conId(U, MA, T4);
  }

  private static Map<String, Object> b5() {
    return conId(U, MA, CB5);
  }

  private static Map<String, Object> lone() {
    return conId(U, MA, CL);
  }

  private static Map<String, Object> tyB5() {
    return tyconId(U, MA, TYB5);
  }

  /** {@code w_ddd x y z = (# x +## y, y +## z, z +## x #)}. */
  private static Map<String, Object> wDddBind() {
    Object body = casePrimRep(
        opPrim("+##",
            List.of(varArg(lid("x", 0)), varArg(lid("y", 1))), List.of("double")),
        localBinder("s", 0, List.of("double")),
        List.of(altDefault(casePrimRep(
            opPrim("+##",
                List.of(varArg(lid("y", 1)), varArg(lid("z", 2))), List.of("double")),
            localBinder("p", 1, List.of("double")),
            List.of(altDefault(casePrimRep(
                opPrim("+##",
                    List.of(varArg(lid("z", 2)), varArg(lid("x", 0))), List.of("double")),
                localBinder("q", 2, List.of("double")),
                List.of(altDefault(conExpr(t3(),
                    List.of(varArg(lid("s", 0)), varArg(lid("p", 1)),
                        varArg(lid("q", 2)))))),
                "double"))),
            "double"))),
        "double");
    return bindEntry(topBinder(U, MA, "w_ddd", List.of("double", "double", "double")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("double")),
                localBinder("y", 1, List.of("double")),
                localBinder("z", 2, List.of("double"))),
            body, List.of("double", "double", "double")));
  }

  /** {@code m_ddd x y z = double2Int# (a +## b +## c)} over {@code w_ddd}. */
  private static Map<String, Object> mDddBind() {
    Object tail = casePrimRep(
        opPrim("+##",
            List.of(varArg(lid("a", 0)), varArg(lid("b", 1))), List.of("double")),
        localBinder("t", 0, List.of("double")),
        List.of(altDefault(casePrimRep(
            opPrim("+##",
                List.of(varArg(lid("t", 0)), varArg(lid("c", 2))), List.of("double")),
            localBinder("u", 1, List.of("double")),
            List.of(altDefault(opPrim("double2Int#",
                List.of(varArg(lid("u", 1))), List.of("int")))),
            "double"))),
        "double");
    Object body = caseMulti(app(gid(U, MA, "w_ddd"),
        List.of(varArg(lid("x", 0)), varArg(lid("y", 1)), varArg(lid("z", 2)))),
        List.of("double", "double", "double"), 3, t3(),
        List.of(localBinder("a", 0, List.of("double")),
            localBinder("b", 1, List.of("double")),
            localBinder("c", 2, List.of("double"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_ddd", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("double")),
                localBinder("y", 1, List.of("double")),
                localBinder("z", 2, List.of("double"))),
            body, List.of("int")));
  }

  /** {@code w_dddd a b c d = (# a +## b, c +## d, a, d #)}: four scalar lanes. */
  private static Map<String, Object> wDdddBind() {
    Object body = casePrimRep(
        opPrim("+##",
            List.of(varArg(lid("a", 0)), varArg(lid("b", 1))), List.of("double")),
        localBinder("s", 0, List.of("double")),
        List.of(altDefault(casePrimRep(
            opPrim("+##",
                List.of(varArg(lid("c", 2)), varArg(lid("d", 3))), List.of("double")),
            localBinder("t", 1, List.of("double")),
            List.of(altDefault(conExpr(t4(),
                List.of(varArg(lid("s", 0)), varArg(lid("t", 1)),
                    varArg(lid("a", 0)), varArg(lid("d", 3)))))),
            "double"))),
        "double");
    return bindEntry(
        topBinder(U, MA, "w_dddd", List.of("double", "double", "double", "double")),
        closureRhs(
            List.of(localBinder("a", 0, List.of("double")),
                localBinder("b", 1, List.of("double")),
                localBinder("c", 2, List.of("double")),
                localBinder("d", 3, List.of("double"))),
            body, List.of("double", "double", "double", "double")));
  }

  /** {@code m_dddd} folds a {@code w_dddd} tuple to {@code double2Int#}. */
  private static Map<String, Object> mDdddBind() {
    Object tail = casePrimRep(
        opPrim("+##",
            List.of(varArg(lid("p", 0)), varArg(lid("q", 1))), List.of("double")),
        localBinder("t", 0, List.of("double")),
        List.of(altDefault(casePrimRep(
            opPrim("+##",
                List.of(varArg(lid("t", 0)), varArg(lid("r", 2))), List.of("double")),
            localBinder("u", 1, List.of("double")),
            List.of(altDefault(casePrimRep(
                opPrim("+##",
                    List.of(varArg(lid("u", 1)), varArg(lid("s", 3))), List.of("double")),
                localBinder("v", 2, List.of("double")),
                List.of(altDefault(opPrim("double2Int#",
                    List.of(varArg(lid("v", 2))), List.of("int")))),
                "double"))),
            "double"))),
        "double");
    Object body = caseMulti(app(gid(U, MA, "w_dddd"),
        List.of(varArg(lid("a", 0)), varArg(lid("b", 1)), varArg(lid("c", 2)),
            varArg(lid("d", 3)))),
        List.of("double", "double", "double", "double"), 4, t4(),
        List.of(localBinder("p", 0, List.of("double")),
            localBinder("q", 1, List.of("double")),
            localBinder("r", 2, List.of("double")),
            localBinder("s", 3, List.of("double"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_dddd", List.of("int")),
        closureRhs(
            List.of(localBinder("a", 0, List.of("double")),
                localBinder("b", 1, List.of("double")),
                localBinder("c", 2, List.of("double")),
                localBinder("d", 3, List.of("double"))),
            body, List.of("int")));
  }

  /** {@code w_dr x r = (# int2Double# x, r #)}: double+reference pair. */
  private static Map<String, Object> wDrBind() {
    Object body = casePrimRep(
        opPrim("int2Double#", List.of(varArg(lid("x", 0))), List.of("double")),
        localBinder("d", 0, List.of("double")),
        List.of(altDefault(conExpr(t2(),
            List.of(varArg(lid("d", 0)), varArg(lid("r", 1)))))),
        "double");
    return bindEntry(topBinder(U, MA, "w_dr", List.of("double", "lifted")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("r", 1, List.of("lifted"))),
            body, List.of("double", "lifted")));
  }

  /** {@code m_drI x r = double2Int# d} over {@code w_dr}. */
  private static Map<String, Object> mDrIBind() {
    Object tail = opPrim("double2Int#", List.of(varArg(lid("d", 0))), List.of("int"));
    Object body = caseMulti(app(gid(U, MA, "w_dr"),
        List.of(varArg(lid("x", 0)), varArg(lid("r", 1)))),
        List.of("double", "lifted"), 2, t2(),
        List.of(localBinder("d", 0, List.of("double")),
            localBinder("o", 1, List.of("lifted"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_drI", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("r", 1, List.of("lifted"))),
            body, List.of("int")));
  }

  /** {@code m_drR x r = o} over {@code w_dr}: reference lane identity. */
  private static Map<String, Object> mDrRBind() {
    Object body = caseMulti(app(gid(U, MA, "w_dr"),
        List.of(varArg(lid("x", 0)), varArg(lid("r", 1)))),
        List.of("double", "lifted"), 2, t2(),
        List.of(localBinder("d", 0, List.of("double")),
            localBinder("o", 1, List.of("lifted"))),
        app(lid("o", 1), List.of()));
    return bindEntry(topBinder(U, MA, "m_drR", List.of("lifted")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("r", 1, List.of("lifted"))),
            body, List.of("lifted")));
  }

  /**
   * {@code w_wdw a b c = (# a, int2Double# (b +# c), c #)}: long-lane
   * formals with a mixed int/double/int result (the cross-module shape:
   * long/Object-only formals, {@code RetWDW} carrier).
   */
  private static Map<String, Object> wWdwBind() {
    Object body = casePrim(
        opPrim("+#",
            List.of(varArg(lid("b", 1)), varArg(lid("c", 2))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(casePrimRep(
            opPrim("int2Double#", List.of(varArg(lid("t", 0))), List.of("double")),
            localBinder("d", 1, List.of("double")),
            List.of(altDefault(conExpr(t3(),
                List.of(varArg(lid("a", 0)), varArg(lid("d", 1)),
                    varArg(lid("c", 2)))))),
            "double"))));
    return bindEntry(topBinder(U, MA, "w_wdw", List.of("int", "int", "int")),
        closureRhs(
            List.of(localBinder("a", 0, List.of("int")),
                localBinder("b", 1, List.of("int")),
                localBinder("c", 2, List.of("int"))),
            body, List.of("int", "double", "int")));
  }

  /** {@code m_wdw} folds a {@code w_wdw} tuple to {@code double2Int# e}. */
  private static Map<String, Object> mWdwBind() {
    Object tail = opPrim("double2Int#", List.of(varArg(lid("e", 1))), List.of("int"));
    Object body = caseMulti(app(gid(U, MA, "w_wdw"),
        List.of(varArg(lid("x", 0)), varArg(lid("y", 1)), varArg(lid("z", 2)))),
        List.of("int", "double", "int"), 3, t3(),
        List.of(localBinder("a", 0, List.of("int")),
            localBinder("e", 1, List.of("double")),
            localBinder("c", 2, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_wdw", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("y", 1, List.of("int")),
                localBinder("z", 2, List.of("int"))),
            body, List.of("int")));
  }

  /**
   * {@code w_s s x y = (# x +# y, x #)} with a zero-width state formal (the
   * state-threaded StateT shape: the worker descriptor elides it).
   */
  private static Map<String, Object> wSBind() {
    Object body = casePrim(
        opPrim("+#",
            List.of(varArg(lid("x", 1)), varArg(lid("y", 2))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(conExpr(t2(),
            List.of(varArg(lid("t", 0)), varArg(lid("x", 1)))))));
    return bindEntry(topBinder(U, MA, "w_s", List.of("int", "int")),
        closureRhs(
            List.of(localBinder("s", 0, List.of()),
                localBinder("x", 1, List.of("int")),
                localBinder("y", 2, List.of("int"))),
            body, List.of("int", "int")));
  }

  /** {@code m_s x y = case w_s void# x y of (# a, b #) -> a +# b}. */
  private static Map<String, Object> mSBind() {
    Object tail = casePrim(
        opPrim("+#",
            List.of(varArg(lid("a", 0)), varArg(lid("b", 1))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(app(lid("t", 0), List.of()))));
    Object body = caseMulti(app(gid(U, MA, "w_s"),
        List.of(varArg(voidId()), varArg(lid("x", 0)), varArg(lid("y", 1)))),
        List.of("int", "int"), 2, t2(),
        List.of(localBinder("a", 0, List.of("int")),
            localBinder("b", 1, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_s", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("y", 1, List.of("int"))),
            body, List.of("int")));
  }

  /**
   * {@code dupR r a b = case a +# b of _ -> B5 r r r r r}: 5-reference
   * constructor build (R5) behind an opaque primop scrutinee. The
   * constructor-specialize scrutinee-inline rule unfolds saturated
   * same-module calls standing directly in a case scrutinee (verified
   * during development: a direct case over a tiny builder call dissolves
   * to the argument before admission, and even a named single-use result
   * is sunk back and dissolved), so a direct call can never justify a
   * worker needed here. A primop scrutinee is opaque
   * to every unfold rule, so this call survives to admission: the R5
   * {@code conApp} gate (the Track E widening) is then load-bearing for
   * the leaf verdict and the emitted {@code $pure} worker.
   */
  private static Map<String, Object> dupRBind() {
    Object body = casePrim(
        opPrim("+#",
            List.of(varArg(lid("a", 1)), varArg(lid("b", 2))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(conExpr(b5(),
            List.of(varArg(lid("r", 0)), varArg(lid("r", 0)),
                varArg(lid("r", 0)), varArg(lid("r", 0)),
                varArg(lid("r", 0)))))));
    return bindEntry(topBinder(U, MA, "dupR", List.of("lifted")),
        closureRhs(
            List.of(localBinder("r", 0, List.of("lifted")),
                localBinder("a", 1, List.of("int")),
                localBinder("b", 2, List.of("int"))),
            body, List.of("lifted")));
  }

  /** {@code m_proj w = case w of B5 a _ _ _ _ -> a}: R5 projection. */
  private static Map<String, Object> mProjBind() {
    Object body = caseAlg(app(lid("w", 0), List.of()),
        localBinder("cb", 0, List.of("lifted")), tyB5(),
        List.of(altData(b5(),
            List.of(localBinder("a", 0, List.of("lifted")),
                localBinder("b", 1, List.of("lifted")),
                localBinder("c", 2, List.of("lifted")),
                localBinder("d", 3, List.of("lifted")),
                localBinder("e", 4, List.of("lifted"))),
            app(lid("a", 0), List.of()))));
    return bindEntry(topBinder(U, MA, "m_proj", List.of("lifted")),
        closureRhs(List.of(localBinder("w", 0, List.of("lifted"))),
            body, List.of("lifted")));
  }

  /**
   * {@code m_dupR r = let w = dupR r 3 5 in m_proj w}: R5 round trip.
   * The builder call sits in a {@code let} (never a case scrutinee, so no
   * unfold rule fires) and the projection is a tail call (likewise
   * opaque), so both calls survive to admission and both callees justify
   * {@code $pure} workers.
   */
  private static Map<String, Object> mDupRBind() {
    Object body = letE(false,
        List.of(bindRhs(localBinder("w", 6, List.of("lifted")),
            closureRhsUpd("updatable", List.of(),
                app(gid(U, MA, "dupR"),
                    List.of(varArg(lid("r", 0)), litArg(numLit("int", "3")),
                        litArg(numLit("int", "5")))),
                List.of("lifted"), List.of(lid("r", 0))))),
        app(gid(U, MA, "m_proj"), List.of(varArg(lid("w", 6)))));
    return bindEntry(topBinder(U, MA, "m_dupR", List.of("lifted")),
        closureRhs(List.of(localBinder("r", 0, List.of("lifted"))),
            body, List.of("lifted")));
  }

  /**
   * {@code sz t acc = case t of { L -> acc; B5 l _ _ _ r ->
   * case 1 +# acc of i -> case sz r i of j -> sz l j }}: a general
   * binary-tree walk over a wide (R5) strict node.
   */
  private static Map<String, Object> szBind() {
    Object armB5 = casePrim(
        opPrim("+#",
            List.of(litArg(numLit("int", "1")), varArg(lid("acc", 1))), List.of("int")),
        localBinder("i", 0, List.of("int")),
        List.of(altDefault(casePrim(
            app(gid(U, MA, "sz"),
                List.of(varArg(lid("r", 4)), varArg(lid("i", 0)))),
            localBinder("j", 1, List.of("int")),
            List.of(altDefault(app(gid(U, MA, "sz"),
                List.of(varArg(lid("l", 0)), varArg(lid("j", 1))))))))));
    Object body = caseAlg(app(lid("t", 0), List.of()),
        localBinder("cb", 0, List.of("lifted")), tyB5(),
        List.of(
            altData(lone(), List.of(), app(lid("acc", 1), List.of())),
            altData(b5(),
                List.of(localBinder("l", 0, List.of("lifted")),
                    localBinder("pa", 1, List.of("lifted")),
                    localBinder("pb", 2, List.of("lifted")),
                    localBinder("pc", 3, List.of("lifted")),
                    localBinder("r", 4, List.of("lifted"))),
                armB5)));
    return bindEntry(topBinder(U, MA, "sz", List.of("int")),
        closureRhs(
            List.of(localBinder("t", 0, List.of("lifted")),
                localBinder("acc", 1, List.of("int"))),
            body, List.of("int")));
  }

  /**
   * {@code m_sz d}: builds {@code B5 (B5 L L L L L) L L L (B5 L L L L L)}
   * (3 nodes) and counts them. Nested lets are single-bind non-recursive
   * chains (V6.5).
   */
  private static Map<String, Object> mSzBind() {
    Object call = app(gid(U, MA, "sz"),
        List.of(varArg(lid("tree", 0)), litArg(numLit("int", "0"))));
    Object tree = letE(false,
        List.of(bindRhs(localBinder("l0", 0, List.of("lifted")), conRhs(lone(), List.of()))),
        letE(false,
            List.of(bindRhs(localBinder("t1", 0, List.of("lifted")),
                conRhs(b5(), List.of(varArg(lid("l0", 0)), varArg(lid("l0", 0)),
                    varArg(lid("l0", 0)), varArg(lid("l0", 0)), varArg(lid("l0", 0)))))),
            letE(false,
                List.of(bindRhs(localBinder("t2", 0, List.of("lifted")),
                    conRhs(b5(), List.of(varArg(lid("l0", 0)), varArg(lid("l0", 0)),
                        varArg(lid("l0", 0)), varArg(lid("l0", 0)),
                        varArg(lid("l0", 0)))))),
                letE(false,
                    List.of(bindRhs(localBinder("tree", 0, List.of("lifted")),
                        conRhs(b5(), List.of(varArg(lid("t1", 0)), varArg(lid("l0", 0)),
                            varArg(lid("l0", 0)), varArg(lid("l0", 0)),
                            varArg(lid("t2", 0)))))),
                    call))));
    return bindEntry(topBinder(U, MA, "m_sz", List.of("int")),
        closureRhs(List.of(localBinder("d", 0, List.of("int"))), tree, List.of("int")));
  }

  /**
   * {@code go n = letrec { up x = ...; down x = ... } in up n}: a general
   * mutually-recursive lifted SCC over {@code Int#}.
   * {@code up x = case x of { 0 -> 0; _ -> down (x -# 1) }},
   * {@code down x = case x of { 0 -> 1; _ -> up (x -# 1) }}.
   */
  private static Map<String, Object> goBind() {
    Object upBody = casePrim(
        opPrim("==#",
            List.of(varArg(lid("x", 2)), litArg(numLit("int", "0"))), List.of("int")),
        localBinder("t", 3, List.of("int")),
        List.of(
            altLit(numLit("int", "1"), litExpr(numLit("int", "0"))),
            altDefault(casePrim(
                opPrim("-#",
                    List.of(varArg(lid("x", 2)), litArg(numLit("int", "1"))),
                    List.of("int")),
                localBinder("n1", 4, List.of("int")),
                List.of(altDefault(app(lid("down", 1), List.of(varArg(lid("n1", 4))))))))));
    Object downBody = casePrim(
        opPrim("==#",
            List.of(varArg(lid("x", 3)), litArg(numLit("int", "0"))), List.of("int")),
        localBinder("u", 4, List.of("int")),
        List.of(
            altLit(numLit("int", "1"), litExpr(numLit("int", "1"))),
            altDefault(casePrim(
                opPrim("-#",
                    List.of(varArg(lid("x", 3)), litArg(numLit("int", "1"))),
                    List.of("int")),
                localBinder("n2", 5, List.of("int")),
                List.of(altDefault(app(lid("up", 0), List.of(varArg(lid("n2", 5))))))))));
    Object upBind = bindRhs(localBinder("up", 0, List.of("lifted")),
        closureRhsFree(List.of(localBinder("x", 2, List.of("int"))), upBody, List.of("int"),
            List.of(lid("down", 1))));
    Object downBind = bindRhs(localBinder("down", 1, List.of("lifted")),
        closureRhsFree(List.of(localBinder("x", 3, List.of("int"))), downBody, List.of("int"),
            List.of(lid("up", 0))));
    Object body = letE(true, List.of(upBind, downBind),
        app(lid("up", 0), List.of(varArg(lid("n", 0)))));
    return bindEntry(topBinder(U, MA, "go", List.of("int")),
        closureRhs(List.of(localBinder("n", 0, List.of("int"))), body, List.of("int")));
  }

  // ------------------------------------------------------- module assembly

  private static byte[] moduleABytes() {
    return docBytes(U, MA,
        List.of(
            bindItem(List.of(wDddBind(), wDdddBind(), wDrBind(), wWdwBind(), wSBind()),
                false),
            bindItem(List.of(mDddBind(), mDdddBind(), mDrIBind(), mDrRBind(), mWdwBind(),
                mSBind()), false),
            bindItem(List.of(dupRBind()), false),
            bindItem(List.of(szBind()), true),
            bindItem(List.of(mProjBind(), mDupRBind(), mSzBind()), false),
            bindItem(List.of(goBind()), false)),
        List.of(externalVoid()), List.of(),
        List.of(
            tupleCtor(U, MA, T2, 2, "UBT2"),
            tupleCtor(U, MA, T3, 3, "UBT3"),
            tupleCtor(U, MA, T4, 4, "UBT4"),
            dataCtor(U, MA, TYB5, CL, 1, List.of()),
            dataCtor(U, MA, TYB5, CB5, 2,
                List.of("lifted", "lifted", "lifted", "lifted", "lifted"))),
        List.of(
            tyconDecl(U, MA, "UBT2", List.of(tyconCtor(U, MA, T2, 1))),
            tyconDecl(U, MA, "UBT3", List.of(tyconCtor(U, MA, T3, 1))),
            tyconDecl(U, MA, "UBT4", List.of(tyconCtor(U, MA, T4, 1))),
            tyconDecl(U, MA, TYB5, List.of(tyconCtor(U, MA, CL, 1),
                tyconCtor(U, MA, CB5, 2)))));
  }

  // ------------------------------------------------------------- module NEB

  private static final String MB = "NEB";

  /** {@code m_xw}: cross-module {@code w_wdw} call (exercises ImportBootstrap). */
  private static Map<String, Object> mXwBind() {
    Object tail = opPrim("double2Int#", List.of(varArg(lid("e", 1))), List.of("int"));
    Object body = caseMulti(app(gid(U, MA, "w_wdw"),
        List.of(varArg(lid("x", 0)), varArg(lid("y", 1)), varArg(lid("z", 2)))),
        List.of("int", "double", "int"), 3, conId(U, MA, T3),
        List.of(localBinder("a", 0, List.of("int")),
            localBinder("e", 1, List.of("double")),
            localBinder("c", 2, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MB, "m_xw", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("y", 1, List.of("int")),
                localBinder("z", 2, List.of("int"))),
            body, List.of("int")));
  }

  private static byte[] moduleBBytes() {
    return docBytes(U, MB,
        List.of(bindItem(List.of(mXwBind()), false)),
        List.of(external(U, MA, "w_wdw", 3, List.of("int", "int", "int"))),
        List.of(importOf(MA)),
        List.of(tupleCtor(U, MA, T3, 3, "UBT3")),
        List.of(tyconDecl(U, MA, "UBT3", List.of(tyconCtor(U, MA, T3, 1)))));
  }

  // ------------------------------------------------------- compile/link/run

  private static Map<String, byte[]> compileDocs(Map<String, byte[]> docs) throws Exception {
    Path work = Files.createTempDirectory("noe-check-");
    List<Path> paths = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : docs.entrySet()) {
      Path p = work.resolve(e.getKey() + ".jstg.json");
      Files.write(p, e.getValue());
      paths.add(p);
    }
    return Main.compile(paths);
  }

  private static byte[] classOf(Map<String, byte[]> files, String simple) {
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith("/" + simple + ".class") || e.getKey().equals(simple + ".class")) {
        return e.getValue();
      }
    }
    return null;
  }

  private static int countMethodsContaining(byte[] classBytes, String frag) throws Exception {
    int n = 0;
    var parsed = java.lang.classfile.ClassFile.of().parse(classBytes);
    for (var method : parsed.methods()) {
      if (method.methodName().stringValue().contains(frag)) {
        n++;
      }
    }
    return n;
  }

  private static int countMethodsEnding(byte[] classBytes, String suffix) throws Exception {
    int n = 0;
    var parsed = java.lang.classfile.ClassFile.of().parse(classBytes);
    for (var method : parsed.methods()) {
      if (method.methodName().stringValue().endsWith(suffix)) {
        n++;
      }
    }
    return n;
  }

  private static int countUnboxedByReturn(byte[] classBytes, String carrier) throws Exception {
    int n = 0;
    // The trailing ';' keeps RetDDD from matching RetDDDD.
    String marker = "UnboxedRet$" + carrier + ";";
    var parsed = java.lang.classfile.ClassFile.of().parse(classBytes);
    for (var method : parsed.methods()) {
      if (method.methodName().stringValue().contains("$unboxed")
          && method.methodType().stringValue().contains(marker)) {
        n++;
      }
    }
    return n;
  }

  private static Fiber linkRun(Map<String, byte[]> files, String module, String entry, int arity,
      List<String> argReps, List<String> resReps, long[] words, Object[] refs, long fuel)
      throws Exception {
    Info info = new Linker(files).link(module, entry, arity, argReps, resReps);
    Fiber f = new Fiber(fuel, 1 << 20, true);
    int nw = 0;
    int nr = 0;
    for (String r : resReps) {
      if (r.equals("lifted")) {
        nr++;
      } else {
        nw++;
      }
    }
    f.pushInfo(Stop.frame(nw, nr));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE for " + module + "." + entry
          + ", got " + status + " fault=" + f.faultMessage());
    }
    return f;
  }

  private interface Throwing<T> {
    T get() throws Exception;
  }

  private static <T> T withProp(String key, String value, Throwing<T> body) throws Exception {
    String prev = System.getProperty(key);
    System.setProperty(key, value);
    try {
      return body.get();
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
  }

  private static void checkLong(String label, Map<String, byte[]> worker,
      Map<String, byte[]> eager, String module, String entry, List<String> argReps,
      List<String> resReps, long[] words, Object[] refs, long expected) throws Exception {
    Fiber w = linkRun(worker, module, entry, argReps.size(), argReps, resReps, words, refs,
        Abi.DEFAULT_FUEL);
    Fiber e = linkRun(eager, module, entry, argReps.size(), argReps, resReps, words, refs,
        Abi.DEFAULT_FUEL);
    check(label + "-worker", w.w[0] == expected, "got " + w.w[0] + ", want " + expected);
    check(label + "-ab", w.w[0] == e.w[0], "worker=" + w.w[0] + " eager=" + e.w[0]);
  }

  private static long dbl(double v) {
    return Double.doubleToLongBits(v);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    // Admission tables first (no compile needed): the widened bounds.
    check("noe-jvmDirect-fixedShape-R5", JvmDirectWorkerLowering.fixedShape(0, 5), "refused");
    check("noe-jvmDirect-fixedShape-R8", JvmDirectWorkerLowering.fixedShape(0, 8), "refused");
    check("noe-jvmDirect-fixedShape-W3R1", JvmDirectWorkerLowering.fixedShape(3, 1), "refused");
    check("noe-jvmDirect-fixedShape-R9", !JvmDirectWorkerLowering.fixedShape(0, 9), "admitted");
    check("noe-jvmDirect-fixedShape-W3R2", !JvmDirectWorkerLowering.fixedShape(3, 2), "admitted");
    var ddd = PureWorkerLowering.carrierShapeFor(
        List.of(Rep.DOUBLE, Rep.DOUBLE, Rep.DOUBLE));
    check("noe-carrier-DDD", ddd != null && ddd.name().equals("RetDDD"),
        "got " + (ddd == null ? "null" : ddd.name()));
    var dr = PureWorkerLowering.carrierShapeFor(List.of(Rep.DOUBLE, Rep.LIFTED));
    check("noe-carrier-DR", dr != null && dr.name().equals("RetDR"),
        "got " + (dr == null ? "null" : dr.name()));
    var wdw = PureWorkerLowering.carrierShapeFor(
        List.of(Rep.WORD, Rep.DOUBLE, Rep.WORD));
    check("noe-carrier-WDW", wdw != null && wdw.name().equals("RetWDW"),
        "got " + (wdw == null ? "null" : wdw.name()));
    var dddd = PureWorkerLowering.carrierShapeFor(
        List.of(Rep.DOUBLE, Rep.DOUBLE, Rep.DOUBLE, Rep.DOUBLE));
    check("noe-carrier-DDDD", dddd != null && dddd.name().equals("RetDDDD"),
        "got " + (dddd == null ? "null" : dddd.name()));
    check("noe-carrier-count", PureWorkerLowering.CARRIER_SHAPES.size() == 39,
        "shapes=" + PureWorkerLowering.CARRIER_SHAPES.size());
    check("noe-carrier-float-refused",
        PureWorkerLowering.carrierShapeFor(List.of(Rep.DOUBLE, Rep.FLOAT)) == null,
        "float lane admitted");

    byte[] bytesA = moduleABytes();
    byte[] bytesB = moduleBBytes();
    Map<String, byte[]> worker = compileDocs(Map.of("NEA", bytesA));
    Map<String, byte[]> eager = withProp("ghcjvm.noUnboxedWorker", "true",
        () -> compileDocs(Map.of("NEA", bytesA)));
    Map<String, byte[]> pureEager = withProp("ghcjvm.noPureWorker", "true",
        () -> compileDocs(Map.of("NEA", bytesA)));
    Map<String, byte[]> jdEager = withProp("ghcjvm.codegen.jvmDirect", "false",
        () -> compileDocs(Map.of("NEA", bytesA)));
    Map<String, byte[]> workerAB = compileDocs(Map.of("NEA", bytesA, "NEB", bytesB));
    Map<String, byte[]> eagerAB = withProp("ghcjvm.noUnboxedWorker", "true",
        () -> compileDocs(Map.of("NEA", bytesA, "NEB", bytesB)));

    byte[] classA = classOf(worker, MA);
    check("noe-class-present", classA != null, "NEA class missing from compile output");
    int nUnboxed = classA == null ? -1 : countMethodsContaining(classA, "$unboxed");
    check("noe-unboxed-present", nUnboxed >= 5, "$unboxed methods: " + nUnboxed);
    byte[] classE = classOf(eager, MA);
    int nUnboxedEager = classE == null ? -1 : countMethodsContaining(classE, "$unboxed");
    check("noe-eager-no-unboxed", nUnboxedEager == 0, "$unboxed methods: " + nUnboxedEager);
    check("noe-carrier-RetDDD", countUnboxedByReturn(classA, "RetDDD") >= 1, "no RetDDD");
    check("noe-carrier-RetDDDD", countUnboxedByReturn(classA, "RetDDDD") >= 1, "no RetDDDD");
    check("noe-carrier-RetDR", countUnboxedByReturn(classA, "RetDR") >= 1, "no RetDR");
    check("noe-carrier-RetWDW", countUnboxedByReturn(classA, "RetWDW") >= 1, "no RetWDW");

    // Wide multi-scalar legs: exact values plus worker/eager agreement.
    // x=1,y=2,z=4 -> sums (3,6,5) -> 14.
    checkLong("noe-ddd", worker, eager, MA, "m_ddd",
        List.of("double", "double", "double"), List.of("int"),
        new long[] {dbl(1.0), dbl(2.0), dbl(4.0)}, new Object[] {}, 14L);
    // a=1,b=2,c=4,d=8 -> (3,12,1,8) -> 24.
    checkLong("noe-dddd", worker, eager, MA, "m_dddd",
        List.of("double", "double", "double", "double"), List.of("int"),
        new long[] {dbl(1.0), dbl(2.0), dbl(4.0), dbl(8.0)}, new Object[] {}, 24L);
    Object token = new Object();
    checkLong("noe-drI", worker, eager, MA, "m_drI",
        List.of("int", "lifted"), List.of("int"), new long[] {7L}, new Object[] {token}, 7L);
    Fiber drw = linkRun(worker, MA, "m_drR", 2, List.of("int", "lifted"), List.of("lifted"),
        new long[] {7L}, new Object[] {token}, Abi.DEFAULT_FUEL);
    Fiber dre = linkRun(eager, MA, "m_drR", 2, List.of("int", "lifted"), List.of("lifted"),
        new long[] {7L}, new Object[] {token}, Abi.DEFAULT_FUEL);
    check("noe-drR-worker", drw.r[0] == token, String.valueOf(drw.r[0]));
    check("noe-drR-ab", drw.r[0] == dre.r[0], "worker=" + drw.r[0] + " eager=" + dre.r[0]);
    // w_wdw(3,5,9): t=14 -> 14.
    checkLong("noe-wdw", worker, eager, MA, "m_wdw",
        List.of("int", "int", "int"), List.of("int"),
        new long[] {3L, 5L, 9L}, new Object[] {}, 14L);
    // Cross-module w_wdw call through ImportBootstrap.
    checkLong("noe-xw", workerAB, eagerAB, MB, "m_xw",
        List.of("int", "int", "int"), List.of("int"),
        new long[] {3L, 5L, 9L}, new Object[] {}, 14L);
    // StateT shape: m_s(5,7) = 12 + 5 = 17.
    checkLong("noe-state", worker, eager, MA, "m_s",
        List.of("int", "int"), List.of("int"), new long[] {5L, 7L}, new Object[] {}, 17L);

    // Wide constructor fields: $pure R5 build plus A/B token identity.
    // (ghcjvm.noPureWorker only reroutes speculation callsites to the eager
    // path; the $pure leaf method itself is emitted in both twins, so the
    // non-vacuity proof here is the worker/eager run agreement below.)
    // Only the builder justifies a worker: the projector matches on an
    // opaque formal, which no straight-line $pure body can lower, so it
    // is correctly refused and runs through its eager entry.
    check("noe-pure-present", countMethodsEnding(classA, "$pure") >= 1,
        "$pure methods: " + countMethodsEnding(classA, "$pure"));
    Fiber pw = linkRun(worker, MA, "m_dupR", 1, List.of("lifted"), List.of("lifted"),
        new long[] {}, new Object[] {token}, Abi.DEFAULT_FUEL);
    Fiber pe = linkRun(pureEager, MA, "m_dupR", 1, List.of("lifted"), List.of("lifted"),
        new long[] {}, new Object[] {token}, Abi.DEFAULT_FUEL);
    check("noe-dupR-worker", pw.r[0] == token, String.valueOf(pw.r[0]));
    check("noe-dupR-ab", pw.r[0] == pe.r[0], "worker=" + pw.r[0] + " eager=" + pe.r[0]);

    // Mutual lifted SCC plus the R5 tree walk: exactly three sibling workers
    // (up, down, sz); the kill-switch twin has none.
    int nJd = countMethodsContaining(classA, "$jvmDirect");
    check("noe-mutual-workers", nJd == 3, "$jvmDirect methods: " + nJd);
    byte[] classJ = classOf(jdEager, MA);
    int nJdEager = classJ == null ? -1 : countMethodsContaining(classJ, "$jvmDirect");
    check("noe-mutual-killed", nJdEager == 0, "$jvmDirect methods: " + nJdEager);
    checkLong("noe-go10", worker, jdEager, MA, "go",
        List.of("int"), List.of("int"), new long[] {10L}, new Object[] {}, 0L);
    checkLong("noe-go9", worker, jdEager, MA, "go",
        List.of("int"), List.of("int"), new long[] {9L}, new Object[] {}, 1L);
    checkLong("noe-go0", worker, jdEager, MA, "go",
        List.of("int"), List.of("int"), new long[] {0L}, new Object[] {}, 0L);
    // R5 tree walk: 3 nodes.
    checkLong("noe-sz", worker, jdEager, MA, "m_sz",
        List.of("int"), List.of("int"), new long[] {0L}, new Object[] {}, 3L);

    if (!FAILURES.isEmpty()) {
      throw new AssertionError("failed: " + FAILURES);
    }
    System.out.println("NofibEGeneralizedAdmissionCheck: " + checks + " checks passed");
  }
}
