// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.management.ManagementFactory;
import java.lang.management.ThreadMXBean;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * Wave 23: multi-result {@code $unboxed} sibling worker ABI via pure-
 * {@code <init>} scalar-replaced return carriers, plus unboxed-tuple
 * {@code $pure} / {@code $pureRec} admission.
 *
 * <p>Module {@code W23A} holds scalar/ref workers returning unboxed tuples
 * ({@code (# Int#, Int# #)}, {@code (# Double#, Double# #)}, {@code (# Word#,
 * Word#, Word# #)}, {@code (# Int#, Double# #)}, {@code (# Int#, a #)}), a
 * nested double-{@code $unboxed} call, and a recursive multi-return loop;
 * single-result entries fold each tuple so outcomes are exactly checkable.
 * Module {@code W23B} calls {@code W23A.w_qr} cross-module through
 * {@code ImportBootstrap}. Every entry runs on both the worker linkage and
 * an eager twin compiled under {@code -Dghcjvm.noUnboxedWorker=true}; the
 * outcomes must agree exactly, and the worker class must actually contain
 * {@code $unboxed} siblings (otherwise the A/B agreement would be vacuous).
 */
public final class Wave23MultiResultUnboxedWorkerCheck {

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  // ---------------------------------------------------------- JSON builders

  /** Sorted map: rendered keys are canonical regardless of put order. */
  private static Map<String, Object> m(Object... kv) {
    Map<String, Object> out = new TreeMap<>();
    for (int i = 0; i < kv.length; i += 2) {
      out.put((String) kv[i], kv[i + 1]);
    }
    return out;
  }

  /** Local binder id (no unit/module, has ord). */
  private static Map<String, Object> lid(String name, int ord) {
    return m("entity", "binding", "name", name, "ns", "v", "ord", ord);
  }

  /** Global binder id (unit/module, no ord). */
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

  private static Map<String, Object> dblLit(String bits) {
    return m("l", "double", "bits", bits);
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

  /**
   * {@code w_loop n acc = case ==# n 0 of { 1 -> (# acc, n #); 0 -> ... }}:
   * self-recursive multi-return loop; the step tail-calls through a nested
   * multi case ({@code $pureRec} carrier when admitted).
   */
  private static Map<String, Object> wLoopBind() {
    Object step = casePrim(
        opPrim("-#",
            List.of(varArg(lid("n", 0)), litArg(numLit("int", "1"))), List.of("int")),
        localBinder("n1", 0, List.of("int")),
        List.of(altDefault(casePrim(
            opPrim("+#",
                List.of(varArg(lid("acc", 1)), varArg(lid("n", 0))), List.of("int")),
            localBinder("a1", 0, List.of("int")),
            List.of(altDefault(caseMulti(
                app(gid(U, MA, "w_loop"),
                    List.of(varArg(lid("n1", 0)), varArg(lid("a1", 0)))),
                List.of("int", "int"), 2, t2(),
                List.of(localBinder("s", 0, List.of("int")),
                    localBinder("t", 1, List.of("int"))),
                conExpr(t2(), List.of(varArg(lid("s", 0)), varArg(lid("t", 1)))))))))));
    Object body = casePrim(
        opPrim("==#",
            List.of(varArg(lid("n", 0)), litArg(numLit("int", "0"))), List.of("int")),
        localBinder("z", 0, List.of("int")),
        List.of(
            altLit(numLit("int", "1"),
                conExpr(t2(), List.of(varArg(lid("acc", 1)), varArg(lid("n", 0))))),
            altDefault(step)));
    return bindEntry(topBinder(U, MA, "w_loop", List.of("int", "int")),
        closureRhs(
            List.of(localBinder("n", 0, List.of("int")),
                localBinder("acc", 1, List.of("int"))),
            body, List.of("int", "int")));
  }

  // ------------------------------------------------------- single-result entries
  //
  // Each entry case-dispatches one worker tuple and folds the lanes to a
  // single result, so outcomes are exactly checkable. The multi case over
  // the worker call is the call-site shape Wave 23 wires to `$unboxed`.

  /** {@code m_qr x y = case w_qr x y of (# q, r #) -> q *# 1000 +# r}. */
  private static Map<String, Object> mQrBind() {
    Object tail = casePrim(
        opPrim("*#",
            List.of(varArg(lid("q", 0)), litArg(numLit("int", "1000"))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(opPrim("+#",
            List.of(varArg(lid("t", 0)), varArg(lid("r", 1))), List.of("int")))));
    Object body = caseMulti(app(gid(U, MA, "w_qr"),
        List.of(varArg(lid("x", 0)), varArg(lid("y", 1)))),
        List.of("int", "int"), 2, t2(),
        List.of(localBinder("q", 0, List.of("int")), localBinder("r", 1, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_qr", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("y", 1, List.of("int"))),
            body, List.of("int")));
  }

  /** {@code m_dd x y = case w_dd x y of (# s, p #) -> double2Int# (s +## p)}. */
  private static Map<String, Object> mDdBind() {
    Object tail = casePrimRep(
        opPrim("+##",
            List.of(varArg(lid("s", 0)), varArg(lid("p", 1))), List.of("double")),
        localBinder("t", 0, List.of("double")),
        List.of(altDefault(opPrim("double2Int#",
            List.of(varArg(lid("t", 0))), List.of("int")))),
        "double");
    Object body = caseMulti(app(gid(U, MA, "w_dd"),
        List.of(varArg(lid("x", 0)), varArg(lid("y", 1)))),
        List.of("double", "double"), 2, t2(),
        List.of(localBinder("s", 0, List.of("double")),
            localBinder("p", 1, List.of("double"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_dd", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("double")),
                localBinder("y", 1, List.of("double"))),
            body, List.of("int")));
  }

  /** {@code m_w3 x y z = case w_w3 x y z of (# a, b, c #) -> a +# b +# c}. */
  private static Map<String, Object> mW3Bind() {
    Object tail = casePrim(
        opPrim("plusWord#",
            List.of(varArg(lid("a", 0)), varArg(lid("b", 1))), List.of("word")),
        localBinder("t", 0, List.of("word")),
        List.of(altDefault(opPrim("plusWord#",
            List.of(varArg(lid("t", 0)), varArg(lid("c", 2))), List.of("word")))));
    Object body = caseMulti(app(gid(U, MA, "w_w3"),
        List.of(varArg(lid("x", 0)), varArg(lid("y", 1)), varArg(lid("z", 2)))),
        List.of("word", "word", "word"), 3, t3(),
        List.of(localBinder("a", 0, List.of("word")), localBinder("b", 1, List.of("word")),
            localBinder("c", 2, List.of("word"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_w3", List.of("word")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("word")), localBinder("y", 1, List.of("word")),
                localBinder("z", 2, List.of("word"))),
            body, List.of("word")));
  }

  /** {@code m_wd x d = case w_wd x d of (# i, e #) -> double2Int# (int2Double# i +## e)}. */
  private static Map<String, Object> mWdBind() {
    Object tail = casePrimRep(
        opPrim("int2Double#", List.of(varArg(lid("i", 0))), List.of("double")),
        localBinder("di", 0, List.of("double")),
        List.of(altDefault(casePrimRep(
            opPrim("+##",
                List.of(varArg(lid("di", 0)), varArg(lid("e", 1))), List.of("double")),
            localBinder("t", 0, List.of("double")),
            List.of(altDefault(opPrim("double2Int#",
                List.of(varArg(lid("t", 0))), List.of("int")))),
            "double"))),
        "double");
    Object body = caseMulti(app(gid(U, MA, "w_wd"),
        List.of(varArg(lid("x", 0)), varArg(lid("d", 1)))),
        List.of("int", "double"), 2, t2(),
        List.of(localBinder("i", 0, List.of("int")),
            localBinder("e", 1, List.of("double"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_wd", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("d", 1, List.of("double"))),
            body, List.of("int")));
  }

  /** {@code m_wr x r = case w_wr x r of (# i, o #) -> o}: ref lane identity. */
  private static Map<String, Object> mWrBind() {
    Object body = caseMulti(app(gid(U, MA, "w_wr"),
        List.of(varArg(lid("x", 0)), varArg(lid("r", 1)))),
        List.of("int", "lifted"), 2, t2(),
        List.of(localBinder("i", 0, List.of("int")),
            localBinder("o", 1, List.of("lifted"))),
        app(lid("o", 1), List.of()));
    return bindEntry(topBinder(U, MA, "m_wr", List.of("lifted")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("r", 1, List.of("lifted"))),
            body, List.of("lifted")));
  }

  /** {@code m_rw x r = case w_rw x r of (# o, i #) -> i +# 1}. */
  private static Map<String, Object> mRwBind() {
    Object tail = casePrim(
        opPrim("+#",
            List.of(varArg(lid("i", 1)), litArg(numLit("int", "1"))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(app(lid("t", 0), List.of()))));
    Object body = caseMulti(app(gid(U, MA, "w_rw"),
        List.of(varArg(lid("x", 0)), varArg(lid("r", 1)))),
        List.of("lifted", "int"), 2, t2(),
        List.of(localBinder("o", 0, List.of("lifted")),
            localBinder("i", 1, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_rw", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("r", 1, List.of("lifted"))),
            body, List.of("int")));
  }

  /** {@code m_rrr1 r = case w_rrr1 r of (# a, b, c #) -> b}. */
  private static Map<String, Object> mRrrBind() {
    Object body = caseMulti(app(gid(U, MA, "w_rrr1"),
        List.of(varArg(lid("r", 0)))),
        List.of("lifted", "lifted", "lifted"), 3, t3(),
        List.of(localBinder("a", 0, List.of("lifted")),
            localBinder("b", 1, List.of("lifted")),
            localBinder("c", 2, List.of("lifted"))),
        app(lid("b", 1), List.of()));
    return bindEntry(topBinder(U, MA, "m_rrr1", List.of("lifted")),
        closureRhs(
            List.of(localBinder("r", 0, List.of("lifted"))),
            body, List.of("lifted")));
  }

  /** {@code m_v x y = case w_v void# x y of (# a, b #) -> a +# b}. */
  private static Map<String, Object> mVBind() {
    Object tail = casePrim(
        opPrim("+#",
            List.of(varArg(lid("a", 0)), varArg(lid("b", 1))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(app(lid("t", 0), List.of()))));
    Object body = caseMulti(app(gid(U, MA, "w_v"),
        List.of(varArg(voidId()), varArg(lid("x", 0)), varArg(lid("y", 1)))),
        List.of("int", "int"), 2, t2(),
        List.of(localBinder("a", 0, List.of("int")), localBinder("b", 1, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_v", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("y", 1, List.of("int"))),
            body, List.of("int")));
  }

  /** {@code m_dbb x r = case w_midb x r of (# a, b #) -> a +# b}. */
  private static Map<String, Object> mDbbBind() {
    Object tail = casePrim(
        opPrim("+#",
            List.of(varArg(lid("a", 0)), varArg(lid("b", 1))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(app(lid("t", 0), List.of()))));
    Object body = caseMulti(app(gid(U, MA, "w_midb"),
        List.of(varArg(lid("x", 0)), varArg(lid("r", 1)))),
        List.of("int", "int"), 2, t2(),
        List.of(localBinder("a", 0, List.of("int")), localBinder("b", 1, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_dbb", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("r", 1, List.of("lifted"))),
            body, List.of("int")));
  }

  /** {@code m_nest x y = case w_nest x y of (# s, f #) -> s *# 1000 +# f}. */
  private static Map<String, Object> mNestBind() {
    Object tail = casePrim(
        opPrim("*#",
            List.of(varArg(lid("s", 0)), litArg(numLit("int", "1000"))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(opPrim("+#",
            List.of(varArg(lid("t", 0)), varArg(lid("f", 1))), List.of("int")))));
    Object body = caseMulti(app(gid(U, MA, "w_nest"),
        List.of(varArg(lid("x", 0)), varArg(lid("y", 1)))),
        List.of("int", "int"), 2, t2(),
        List.of(localBinder("s", 0, List.of("int")), localBinder("f", 1, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_nest", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("y", 1, List.of("int"))),
            body, List.of("int")));
  }

  /** {@code m_loop n = case w_loop n 0 of (# s, t #) -> s +# t}. */
  private static Map<String, Object> mLoopBind() {
    Object tail = opPrim("+#",
        List.of(varArg(lid("s", 0)), varArg(lid("t", 1))), List.of("int"));
    Object body = caseMulti(app(gid(U, MA, "w_loop"),
        List.of(varArg(lid("n", 0)), litArg(numLit("int", "0")))),
        List.of("int", "int"), 2, t2(),
        List.of(localBinder("s", 0, List.of("int")), localBinder("t", 1, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MA, "m_loop", List.of("int")),
        closureRhs(List.of(localBinder("n", 0, List.of("int"))), body, List.of("int")));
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

  private static Map<String, Object> closureRhs(
      List<Object> args, Object body, List<String> typeReps) {
    return m("args", args, "body", body, "ccs", "dont-care", "free", List.of(),
        "kind", "closure", "type_reps", typeReps, "update", "reentrant");
  }

  private static Map<String, Object> bindEntry(Map<String, Object> binder, Map<String, Object> rhs) {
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

  private static Map<String, Object> tyconDecl(
      String unit, String module, String name, String ctor) {
    return m("constructors", List.of(m("id", conId(unit, module, ctor), "tag", 1)),
        "id", tyconId(unit, module, name));
  }

  private static Map<String, Object> external(
      String unit, String module, String name, int arity, List<String> formalReps) {
    return m("arity", arity, "details", "other", "id", gid(unit, module, name),
        "lf", "function", "reps", formalReps);
  }

  private static Map<String, Object> importOf(String module) {
    return m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "module", module);
  }

  private static byte[] docBytes(String unit, String module, List<Object> bindings,
      List<Object> externals, List<Object> imports, List<Object> ctors, List<Object> tycons) {
    Map<String, Object> doc = m("bindings", bindings, "constructors", ctors,
        "externals", externals, "format", "jstg",
        "interface", m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", imports),
        "module", m("name", module, "unit", unit),
        "opt", "-O1", "opt_flags", List.of(),
        "producer", m("frontend", "w23-check", "ghc", "9.14"),
        "profile", m("jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64",
            "profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "word_bits", 64),
        "requires", List.of(), "tycons", tycons, "version", "2.0-draft");
    return ghcjvm.rts.Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  // ------------------------------------------------------------- module W23A

  private static final String U = "u";
  private static final String MA = "W23A";
  private static final String T2 = "(#,#)";
  private static final String T3 = "(#,,#)";

  private static Map<String, Object> t2() {
    return conId(U, MA, T2);
  }

  private static Map<String, Object> t3() {
    return conId(U, MA, T3);
  }

  /** {@code w_qr x y = case quotInt# x y of q -> case remInt# x y of r -> (# q, r #)}. */
  private static Map<String, Object> wQrBind() {
    Object body = casePrim(
        opPrim("quotInt#",
            List.of(varArg(lid("x", 0)), varArg(lid("y", 1))), List.of("int")),
        localBinder("q", 0, List.of("int")),
        List.of(altDefault(casePrim(
            opPrim("remInt#",
                List.of(varArg(lid("x", 0)), varArg(lid("y", 1))), List.of("int")),
            localBinder("r", 0, List.of("int")),
            List.of(altDefault(conExpr(t2(),
                List.of(varArg(lid("q", 0)), varArg(lid("r", 0))))))))));
    return bindEntry(topBinder(U, MA, "w_qr", List.of("int", "int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")), localBinder("y", 1, List.of("int"))),
            body, List.of("int", "int")));
  }

  /** {@code w_dd x y = (# x +## y, x *## y #)} via nested prim cases. */
  private static Map<String, Object> wDdBind() {
    Object body = casePrimRep(
        opPrim("+##",
            List.of(varArg(lid("x", 0)), varArg(lid("y", 1))), List.of("double")),
        localBinder("s", 0, List.of("double")),
        List.of(altDefault(casePrimRep(
            opPrim("*##",
                List.of(varArg(lid("x", 0)), varArg(lid("y", 1))), List.of("double")),
            localBinder("p", 0, List.of("double")),
            List.of(altDefault(conExpr(t2(),
                List.of(varArg(lid("s", 0)), varArg(lid("p", 0)))))),
            "double"))),
        "double");
    return bindEntry(topBinder(U, MA, "w_dd", List.of("double", "double")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("double")),
                localBinder("y", 1, List.of("double"))),
            body, List.of("double", "double")));
  }

  /** {@code w_w3 x y z = (# x +# y, x *# y, t1 +# z #)} with word lanes. */
  private static Map<String, Object> wW3Bind() {
    Object body = casePrim(
        opPrim("plusWord#",
            List.of(varArg(lid("x", 0)), varArg(lid("y", 1))), List.of("word")),
        localBinder("t1", 0, List.of("word")),
        List.of(altDefault(casePrim(
            opPrim("timesWord#",
                List.of(varArg(lid("x", 0)), varArg(lid("y", 1))), List.of("word")),
            localBinder("t2", 0, List.of("word")),
            List.of(altDefault(casePrim(
                opPrim("plusWord#",
                    List.of(varArg(lid("t1", 0)), varArg(lid("z", 2))), List.of("word")),
                localBinder("t3", 0, List.of("word")),
                List.of(altDefault(conExpr(t3(), List.of(
                    varArg(lid("t3", 0)), varArg(lid("t2", 0)), varArg(lid("t1", 0)))))))))))));
    return bindEntry(topBinder(U, MA, "w_w3", List.of("word", "word", "word")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("word")), localBinder("y", 1, List.of("word")),
                localBinder("z", 2, List.of("word"))),
            body, List.of("word", "word", "word")));
  }

  /** {@code w_wd x d = (# x +# 1, d *## 2.0 #)}: mixed scalar lanes. */
  private static Map<String, Object> wWdBind() {
    Object body = casePrim(
        opPrim("+#",
            List.of(varArg(lid("x", 0)), litArg(numLit("int", "1"))), List.of("int")),
        localBinder("xi", 0, List.of("int")),
        List.of(altDefault(casePrimRep(
            opPrim("*##",
                List.of(varArg(lid("d", 1)), litArg(dblLit("4000000000000000"))),
                List.of("double")),
            localBinder("dd", 0, List.of("double")),
            List.of(altDefault(conExpr(t2(),
                List.of(varArg(lid("xi", 0)), varArg(lid("dd", 0)))))),
            "double"))));
    return bindEntry(topBinder(U, MA, "w_wd", List.of("int", "double")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("d", 1, List.of("double"))),
            body, List.of("int", "double")));
  }

  /** {@code w_wr x r = (# x, r #)}: word lane plus a lifted ref lane. */
  private static Map<String, Object> wWrBind() {
    Object body = conExpr(t2(), List.of(varArg(lid("x", 0)), varArg(lid("r", 1))));
    return bindEntry(topBinder(U, MA, "w_wr", List.of("int", "lifted")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("r", 1, List.of("lifted"))),
            body, List.of("int", "lifted")));
  }

  /** {@code w_rw x r = (# r, x #)}: order-variant ref/word carrier. */
  private static Map<String, Object> wRwBind() {
    Object body = conExpr(t2(), List.of(varArg(lid("r", 1)), varArg(lid("x", 0))));
    return bindEntry(topBinder(U, MA, "w_rw", List.of("lifted", "int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("r", 1, List.of("lifted"))),
            body, List.of("lifted", "int")));
  }

  /** {@code w_rrr1 r = (# r, r, r #)}: three reference lanes. */
  private static Map<String, Object> wRrrBind() {
    Object body = conExpr(t3(),
        List.of(varArg(lid("r", 0)), varArg(lid("r", 0)), varArg(lid("r", 0))));
    return bindEntry(topBinder(U, MA, "w_rrr1", List.of("lifted", "lifted", "lifted")),
        closureRhs(
            List.of(localBinder("r", 0, List.of("lifted"))),
            body, List.of("lifted", "lifted", "lifted")));
  }

  /**
   * {@code w_v s x y = case x +# y of t -> (# t, x #)} with a zero-width
   * {@code s} formal: the worker descriptor elides it while scope stays
   * intact.
   */
  private static Map<String, Object> wVBind() {
    Object body = casePrim(
        opPrim("+#",
            List.of(varArg(lid("x", 1)), varArg(lid("y", 2))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(conExpr(t2(),
            List.of(varArg(lid("t", 0)), varArg(lid("x", 1)))))));
    return bindEntry(topBinder(U, MA, "w_v", List.of("int", "int")),
        closureRhs(
            List.of(localBinder("s", 0, List.of()),
                localBinder("x", 1, List.of("int")),
                localBinder("y", 2, List.of("int"))),
            body, List.of("int", "int")));
  }

  /** Global {@code void#} token (fixture shape: no ord, ghc-internal). */
  private static Map<String, Object> voidId() {
    return m("entity", "binding", "module", "GHC.Internal.Prim", "name", "void#", "ns", "v",
        "unit", "ghc-internal");
  }

  private static Map<String, Object> externalVoid() {
    return m("arity", 0, "details", "other", "id", voidId(), "lf", "absent", "reps",
        List.of());
  }

  private static Map<String, Object> unitHash0() {
    return conId("ghc-internal", "GHC.Internal.Types", "(##)");
  }

  /** Void sequencing case: {@code case scrut of (# #) -> rhs}. */
  private static Map<String, Object> caseVoid(Object scrut, Object rhs) {
    return m("alt_type", m("arity", 0, "t", "multi"), "alts",
        List.of(m("binders", List.of(),
            "con", m("c", "data", "con", unitHash0()), "rhs", rhs)),
        "binder", localBinder("ds", 0, List.of()), "e", "case", "scrut", scrut);
  }

  /**
   * {@code w_midb x r = case touch# r void# of (# #) -> (# x, x #)}: shaped
   * but impure (untracked primop scrutinee), so the pure worker refuses it
   * while the {@code $direct}-backed sibling fires.
   */
  private static Map<String, Object> wMidbBind() {
    Object seq = caseVoid(
        opPrim("touch#", List.of(varArg(lid("r", 1)), varArg(voidId())), List.of()),
        conExpr(t2(), List.of(varArg(lid("x", 0)), varArg(lid("x", 0)))));
    return bindEntry(topBinder(U, MA, "w_midb", List.of("int", "int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("r", 1, List.of("lifted"))),
            seq, List.of("int", "int")));
  }

  /**
   * {@code w_nest x y = case w_qr x y of (# a, b #) -> case w_qr a b of
   * (# c, d #) -> (# c +# d, c -# d #)}: two sequential {@code $unboxed}
   * calls whose carriers must not clobber each other.
   */
  private static Map<String, Object> wNestBind() {
    Object tail = casePrim(
        opPrim("+#",
            List.of(varArg(lid("c", 0)), varArg(lid("d", 1))), List.of("int")),
        localBinder("s", 0, List.of("int")),
        List.of(altDefault(casePrim(
            opPrim("-#",
                List.of(varArg(lid("c", 0)), varArg(lid("d", 1))), List.of("int")),
            localBinder("f", 0, List.of("int")),
            List.of(altDefault(conExpr(t2(),
                List.of(varArg(lid("s", 0)), varArg(lid("f", 0))))))))));
    Object outer = caseMulti(app(gid(U, MA, "w_qr"),
        List.of(varArg(lid("a", 0)), varArg(lid("b", 1)))),
        List.of("int", "int"), 2, t2(),
        List.of(localBinder("c", 0, List.of("int")), localBinder("d", 1, List.of("int"))),
        tail);
    Object body = caseMulti(app(gid(U, MA, "w_qr"),
        List.of(varArg(lid("x", 0)), varArg(lid("y", 1)))),
        List.of("int", "int"), 2, t2(),
        List.of(localBinder("a", 0, List.of("int")), localBinder("b", 1, List.of("int"))),
        outer);
    return bindEntry(topBinder(U, MA, "w_nest", List.of("int", "int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")), localBinder("y", 1, List.of("int"))),
            body, List.of("int", "int")));
  }

  private static List<Object> w23aCtors() {
    return List.of(tupleCtor(U, MA, T2, 2, "UBT2"), tupleCtor(U, MA, T3, 3, "UBT3"),
        tupleCtor("ghc-internal", "GHC.Internal.Types", "(##)", 0, "Unit#"));
  }

  private static List<Object> w23aTycons() {
    return List.of(tyconDecl(U, MA, "UBT2", T2), tyconDecl(U, MA, "UBT3", T3),
        tyconDecl("ghc-internal", "GHC.Internal.Types", "Unit#", "(##)"));
  }

  private static byte[] moduleABytes() {
    return docBytes(U, MA,
        List.of(
            bindItem(
                List.of(wQrBind(), wDdBind(), wW3Bind(), wWdBind(), wWrBind(), wRwBind(),
                    wRrrBind(), wVBind(), wMidbBind()),
                false),
            bindItem(List.of(wNestBind()), false),
            bindItem(List.of(wLoopBind()), true),
            bindItem(List.of(mQrBind(), mDdBind(), mW3Bind(), mWdBind(), mWrBind(), mRwBind(),
                mRrrBind(), mVBind(), mDbbBind(), mNestBind(), mLoopBind()), false)),
        List.of(externalVoid()), List.of(), w23aCtors(), w23aTycons());
  }

  /** {@code m_cross x y = case W23A.w_qr x y of (# q, r #) -> q *# 1000 +# r}. */
  private static Map<String, Object> mCrossBind() {
    Object tail = casePrim(
        opPrim("*#",
            List.of(varArg(lid("q", 0)), litArg(numLit("int", "1000"))), List.of("int")),
        localBinder("t", 0, List.of("int")),
        List.of(altDefault(opPrim("+#",
            List.of(varArg(lid("t", 0)), varArg(lid("r", 1))), List.of("int")))));
    Object body = caseMulti(app(gid(U, MA, "w_qr"),
        List.of(varArg(lid("x", 0)), varArg(lid("y", 1)))),
        List.of("int", "int"), 2, conId(U, MA, T2),
        List.of(localBinder("q", 0, List.of("int")), localBinder("r", 1, List.of("int"))),
        tail);
    return bindEntry(topBinder(U, MB, "m_cross", List.of("int")),
        closureRhs(
            List.of(localBinder("x", 0, List.of("int")),
                localBinder("y", 1, List.of("int"))),
            body, List.of("int")));
  }

  // ------------------------------------------------------------- module W23B

  private static final String MB = "W23B";

  private static byte[] moduleBBytes() {
    return docBytes(U, MB,
        List.of(bindItem(List.of(mCrossBind()), false)),
        List.of(external(U, MA, "w_qr", 2, List.of("int", "int"))),
        List.of(importOf(MA)),
        List.of(tupleCtor(U, MA, T2, 2, "UBT2")),
        List.of(tyconDecl(U, MA, "UBT2", T2)));
  }

  // ------------------------------------------------------- compile/link/run

  private static Map<String, byte[]> compileDocs(Map<String, byte[]> docs) throws Exception {
    Path work = Files.createTempDirectory("w23-check-");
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

  private static int countUnboxed(byte[] classBytes) throws Exception {
    int n = 0;
    var parsed = java.lang.classfile.ClassFile.of().parse(classBytes);
    for (var method : parsed.methods()) {
      if (method.methodName().stringValue().contains("$unboxed")) {
        n++;
      }
    }
    return n;
  }

  private static int countUnboxedByReturn(byte[] classBytes, String carrier) throws Exception {
    int n = 0;
    var parsed = java.lang.classfile.ClassFile.of().parse(classBytes);
    for (var method : parsed.methods()) {
      if (method.methodName().stringValue().contains("$unboxed")
          && method.methodType().stringValue().contains(carrier)) {
        n++;
      }
    }
    return n;
  }

  private static boolean hasMethod(byte[] classBytes, String name) throws Exception {
    var parsed = java.lang.classfile.ClassFile.of().parse(classBytes);
    for (var method : parsed.methods()) {
      if (method.methodName().stringValue().equals(name)) {
        return true;
      }
    }
    return false;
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

  /**
   * All thirty-nine carrier shapes resolve through the single admission table,
   * order included (WR vs RW, WD vs DW, WWR vs RWW, WRR vs RRW, DR vs RD,
   * every word/double order variant at arities 3-4).
   */
  private static void checkCarrierShapes() {
    record Shape(String name, List<ghcjvm.compiler.Jstg.Rep> lanes) {}
    var intR = ghcjvm.compiler.Jstg.Rep.INT;
    var wordR = ghcjvm.compiler.Jstg.Rep.WORD;
    var doubleR = ghcjvm.compiler.Jstg.Rep.DOUBLE;
    var refR = ghcjvm.compiler.Jstg.Rep.LIFTED;
    List<Shape> shapes = List.of(
        new Shape("RetWW", List.of(wordR, wordR)),
        new Shape("RetWWW", List.of(wordR, wordR, wordR)),
        new Shape("RetWWWW", List.of(wordR, wordR, wordR, wordR)),
        new Shape("RetWD", List.of(wordR, doubleR)),
        new Shape("RetDW", List.of(doubleR, wordR)),
        new Shape("RetDD", List.of(doubleR, doubleR)),
        new Shape("RetWR", List.of(wordR, refR)),
        new Shape("RetRW", List.of(refR, wordR)),
        new Shape("RetW2R1", List.of(wordR, wordR, refR)),
        new Shape("RetRWW", List.of(refR, wordR, wordR)),
        new Shape("RetWRR", List.of(wordR, refR, refR)),
        new Shape("RetRRW", List.of(refR, refR, wordR)),
        new Shape("RetRR", List.of(refR, refR)),
        new Shape("RetRRR", List.of(refR, refR, refR)),
        new Shape("RetRRRR", List.of(refR, refR, refR, refR)),
        new Shape("RetDR", List.of(doubleR, refR)),
        new Shape("RetRD", List.of(refR, doubleR)),
        new Shape("RetDDD", List.of(doubleR, doubleR, doubleR)),
        new Shape("RetWWD", List.of(wordR, wordR, doubleR)),
        new Shape("RetWDW", List.of(wordR, doubleR, wordR)),
        new Shape("RetDWW", List.of(doubleR, wordR, wordR)),
        new Shape("RetWDD", List.of(wordR, doubleR, doubleR)),
        new Shape("RetDWD", List.of(doubleR, wordR, doubleR)),
        new Shape("RetDDW", List.of(doubleR, doubleR, wordR)),
        new Shape("RetDDDD", List.of(doubleR, doubleR, doubleR, doubleR)),
        new Shape("RetDWWW", List.of(doubleR, wordR, wordR, wordR)),
        new Shape("RetWDWW", List.of(wordR, doubleR, wordR, wordR)),
        new Shape("RetWWDW", List.of(wordR, wordR, doubleR, wordR)),
        new Shape("RetWWWD", List.of(wordR, wordR, wordR, doubleR)),
        new Shape("RetDDWW", List.of(doubleR, doubleR, wordR, wordR)),
        new Shape("RetDWDW", List.of(doubleR, wordR, doubleR, wordR)),
        new Shape("RetDWWD", List.of(doubleR, wordR, wordR, doubleR)),
        new Shape("RetWDDW", List.of(wordR, doubleR, doubleR, wordR)),
        new Shape("RetWDWD", List.of(wordR, doubleR, wordR, doubleR)),
        new Shape("RetWWDD", List.of(wordR, wordR, doubleR, doubleR)),
        new Shape("RetDDDW", List.of(doubleR, doubleR, doubleR, wordR)),
        new Shape("RetDDWD", List.of(doubleR, doubleR, wordR, doubleR)),
        new Shape("RetDWDD", List.of(doubleR, wordR, doubleR, doubleR)),
        new Shape("RetWDDD", List.of(wordR, doubleR, doubleR, doubleR)));
    check("w23-shapes-count", PureWorkerLowering.CARRIER_SHAPES.size() == 39,
        "shapes=" + PureWorkerLowering.CARRIER_SHAPES.size());
    for (Shape s : shapes) {
      var got = PureWorkerLowering.carrierShapeFor(s.lanes());
      check("w23-shape-" + s.name(), got != null && got.name().equals(s.name()),
          "got=" + (got == null ? "null" : got.name()));
    }
  }

  /** Zero-width formals (null, empty, all-VOID) are elided lane carriers. */
  private static void checkVoidFormals() {
    var id = new ghcjvm.compiler.Jstg.Ident("k", "binding", "u", null, "v", "s", null, 0);
    check("w23-void-null", PureWorkerLowering.isVoidBinder(
        new ghcjvm.compiler.Jstg.Binder(id, null, false)), "null reps");
    check("w23-void-empty", PureWorkerLowering.isVoidBinder(
        new ghcjvm.compiler.Jstg.Binder(id, List.of(), false)), "empty reps");
    check("w23-void-void", PureWorkerLowering.isVoidBinder(new ghcjvm.compiler.Jstg.Binder(id,
        List.of(ghcjvm.compiler.Jstg.Rep.VOID), false)), "void rep");
    check("w23-void-word", !PureWorkerLowering.isVoidBinder(new ghcjvm.compiler.Jstg.Binder(id,
        List.of(ghcjvm.compiler.Jstg.Rep.INT), false)), "int rep");
  }

  /**
   * Order-exact carrier construction from the register banks, covering the
   * new shapes (order variants must not alias each other).
   */
  private static void checkFromCarrier() throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    Object r0 = new Object();
    Object r1 = new Object();
    f.w[0] = 11L;
    f.w[1] = 22L;
    f.r[0] = r0;
    f.r[1] = r1;
    var rw = (ghcjvm.rts.UnboxedRet.RetRW) ghcjvm.rts.UnboxedRet.fromCarrier(
        ghcjvm.rts.UnboxedRet.RetRW.class, f);
    check("w23-carrier-rw", rw.r0 == r0 && rw.w0 == f.w[0],
        "r0=" + rw.r0 + " w0=" + rw.w0);
    f.r[0] = r0;
    f.r[1] = r1;
    f.r[2] = r0;
    var rrr = (ghcjvm.rts.UnboxedRet.RetRRR) ghcjvm.rts.UnboxedRet.fromCarrier(
        ghcjvm.rts.UnboxedRet.RetRRR.class, f);
    check("w23-carrier-rrr", rrr.r0 == r0 && rrr.r1 == r1 && rrr.r2 == r0, "lanes");
    f.w[0] = Double.doubleToLongBits(1.5);
    f.w[1] = 33L;
    var dw = (ghcjvm.rts.UnboxedRet.RetDW) ghcjvm.rts.UnboxedRet.fromCarrier(
        ghcjvm.rts.UnboxedRet.RetDW.class, f);
    check("w23-carrier-dw", dw.d0 == 1.5 && dw.w0 == 33L, "d0=" + dw.d0 + " w0=" + dw.w0);
    // Track E: exact-class construction covers a wide multi-double carrier.
    f.w[0] = Double.doubleToLongBits(1.5);
    f.w[1] = Double.doubleToLongBits(2.5);
    f.w[2] = Double.doubleToLongBits(3.5);
    var ddd = (ghcjvm.rts.UnboxedRet.RetDDD) ghcjvm.rts.UnboxedRet.fromCarrier(
        ghcjvm.rts.UnboxedRet.RetDDD.class, f);
    check("w23-carrier-ddd", ddd.d0 == 1.5 && ddd.d1 == 2.5 && ddd.d2 == 3.5,
        "d=" + ddd.d0 + "," + ddd.d1 + "," + ddd.d2);
    // Wave 28A guardrail: carriers are pure-<init> data (no static state,
    // all instance fields final) so C2/Graal scalar-replace them.
    for (Class<?> c : ghcjvm.rts.UnboxedRet.class.getDeclaredClasses()) {
      for (var fld : c.getDeclaredFields()) {
        check("w23-carrier-pure-" + c.getSimpleName() + "." + fld.getName(),
            !java.lang.reflect.Modifier.isStatic(fld.getModifiers())
                && java.lang.reflect.Modifier.isFinal(fld.getModifiers()),
            "field not pure-<init>");
      }
    }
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

  private static long runLong(Map<String, byte[]> files, String module, String entry,
      List<String> argReps, List<String> resReps, long[] words, long fuel) throws Exception {
    Fiber f = linkRun(files, module, entry, argReps.size(), argReps, resReps, words,
        new Object[] {}, fuel);
    return f.w[0];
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
      List<String> resReps, long[] words, long expected) throws Exception {
    long w = runLong(worker, module, entry, argReps, resReps, words, Abi.DEFAULT_FUEL);
    long e = runLong(eager, module, entry, argReps, resReps, words, Abi.DEFAULT_FUEL);
    check(label + "-worker", w == expected, "got " + w + ", want " + expected);
    check(label + "-ab", w == e, "worker=" + w + " eager=" + e);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    byte[] bytesA = moduleABytes();
    byte[] bytesB = moduleBBytes();
    Map<String, byte[]> worker = compileDocs(Map.of("W23A", bytesA));
    Map<String, byte[]> eager = withProp("ghcjvm.noUnboxedWorker", "true",
        () -> compileDocs(Map.of("W23A", bytesA)));
    Map<String, byte[]> workerAB = compileDocs(Map.of("W23A", bytesA, "W23B", bytesB));
    Map<String, byte[]> eagerAB = withProp("ghcjvm.noUnboxedWorker", "true",
        () -> compileDocs(Map.of("W23A", bytesA, "W23B", bytesB)));

    // The A/B agreement below is only meaningful if the worker linkage
    // actually engaged: the W23A class must carry $unboxed siblings, and
    // the kill-switch twin must not.
    byte[] classA = classOf(worker, MA);
    check("w23-class-present", classA != null, "W23A class missing from compile output");
    int nUnboxed = classA == null ? -1 : countUnboxed(classA);
    check("w23-unboxed-present", nUnboxed >= 5, "$unboxed methods: " + nUnboxed);
    byte[] classE = classOf(eager, MA);
    int nUnboxedEager = classE == null ? -1 : countUnboxed(classE);
    check("w23-eager-no-unboxed", nUnboxedEager == 0, "$unboxed methods: " + nUnboxedEager);

    // Leaf shapes, exact lane values plus worker/eager agreement.
    checkLong("w23-qr", worker, eager, MA, "m_qr",
        List.of("int", "int"), List.of("int"), new long[] {50L, 7L}, 7001L);
    checkLong("w23-dd", worker, eager, MA, "m_dd",
        List.of("double", "double"), List.of("int"),
        new long[] {Double.doubleToLongBits(1.0), Double.doubleToLongBits(2.0)}, 5L);
    checkLong("w23-w3", worker, eager, MA, "m_w3",
        List.of("word", "word", "word"), List.of("word"),
        new long[] {2L, 3L, 5L}, 21L);
    checkLong("w23-wd", worker, eager, MA, "m_wd",
        List.of("int", "double"), List.of("int"),
        new long[] {5L, Double.doubleToLongBits(2.0)}, 10L);
    checkLong("w23-nest", worker, eager, MA, "m_nest",
        List.of("int", "int"), List.of("int"), new long[] {50L, 7L}, 7007L);
    checkLong("w23-loop0", worker, eager, MA, "m_loop",
        List.of("int"), List.of("int"), new long[] {0L}, 0L);
    checkLong("w23-loop10", worker, eager, MA, "m_loop",
        List.of("int"), List.of("int"), new long[] {10L}, 55L);
    checkLong("w23-cross", workerAB, eagerAB, MB, "m_cross",
        List.of("int", "int"), List.of("int"), new long[] {50L, 7L}, 7001L);

    // Ref lane: the token object must round-trip identically on both paths.
    Object token = new Object();
    Fiber fw = linkRun(worker, MA, "m_wr", 2, List.of("int", "lifted"), List.of("lifted"),
        new long[] {42L}, new Object[] {token}, Abi.DEFAULT_FUEL);
    Fiber fe = linkRun(eager, MA, "m_wr", 2, List.of("int", "lifted"), List.of("lifted"),
        new long[] {42L}, new Object[] {token}, Abi.DEFAULT_FUEL);
    check("w23-wr-worker", fw.r[0] == token, String.valueOf(fw.r[0]));
    check("w23-wr-ab", fw.r[0] == fe.r[0], "worker=" + fw.r[0] + " eager=" + fe.r[0]);

    // Order-variant carrier: w_rw returns (# r, x #), so m_rw sees i == x.
    checkLong("w23-rw", worker, eager, MA, "m_rw",
        List.of("int", "lifted"), List.of("int"), new long[] {5L}, new Object[] {token},
        6L);
    // Three ref lanes round-trip identically.
    Fiber frw = linkRun(worker, MA, "m_rrr1", 1, List.of("lifted"), List.of("lifted"),
        new long[] {}, new Object[] {token}, Abi.DEFAULT_FUEL);
    Fiber fre = linkRun(eager, MA, "m_rrr1", 1, List.of("lifted"), List.of("lifted"),
        new long[] {}, new Object[] {token}, Abi.DEFAULT_FUEL);
    check("w23-rrr-worker", frw.r[0] == token, String.valueOf(frw.r[0]));
    check("w23-rrr-ab", frw.r[0] == fre.r[0], "worker=" + frw.r[0] + " eager=" + fre.r[0]);
    // Zero-width formal: w_v's State# formal is elided from the descriptor.
    checkLong("w23-void", worker, eager, MA, "m_v",
        List.of("int", "int"), List.of("int"), new long[] {5L, 7L}, 17L);
    // $direct-backed sibling: w_midb threads touch# (impure), so only the
    // wrapper fires; the push-first caller must agree exactly with eager.
    Fiber fdbw = linkRun(worker, MA, "m_dbb", 2, List.of("int", "lifted"), List.of("int"),
        new long[] {50L}, new Object[] {token}, Abi.DEFAULT_FUEL);
    Fiber fdbe = linkRun(eager, MA, "m_dbb", 2, List.of("int", "lifted"), List.of("int"),
        new long[] {50L}, new Object[] {token}, Abi.DEFAULT_FUEL);
    check("w23-directbacked-worker", fdbw.w[0] == 100L, "got " + fdbw.w[0]);
    check("w23-directbacked-ab", fdbw.w[0] == fdbe.w[0],
        "worker=" + fdbw.w[0] + " eager=" + fdbe.w[0]);
    // New carriers actually emitted (order-variant + triple-ref siblings).
    check("w23-carrier-rw", countUnboxedByReturn(classA, "RetRW") >= 1, "no RetRW sibling");
    check("w23-carrier-rrr", countUnboxedByReturn(classA, "RetRRR") >= 1,
        "no RetRRR sibling");
    check("w23-directbacked-present", hasMethod(classA, "unboxedBounce"),
        "no direct-backed cold helper");
    // Admission table: all fifteen shapes resolve, order included.
    checkCarrierShapes();
    checkVoidFormals();
    checkFromCarrier();

    // Small-fuel mid-recursion run: yields/bounces must still complete exact.
    Fiber ff = linkRun(worker, MA, "m_loop", 1, List.of("int"), List.of("int"),
        new long[] {10L}, new Object[] {}, 1024L);
    check("w23-fuel", ff.w[0] == 55L, "got " + ff.w[0]);

    // Allocation: 1000 steady-state iters stay bounded; worker <= eager.
    allocBound(worker, eager);

    if (!FAILURES.isEmpty()) {
      throw new AssertionError("failed: " + FAILURES);
    }
    System.out.println("Wave23MultiResultUnboxedWorkerCheck: " + checks + " checks passed");
  }

  private static void allocBound(Map<String, byte[]> worker, Map<String, byte[]> eager)
      throws Exception {
    ThreadMXBean mx = ManagementFactory.getThreadMXBean();
    if (!(mx instanceof com.sun.management.ThreadMXBean sun)
        || !sun.isThreadAllocatedMemorySupported()) {
      System.out.println("ok w23-alloc-bounded # skipped (no thread allocation support)");
      return;
    }
    if (!sun.isThreadAllocatedMemoryEnabled()) {
      sun.setThreadAllocatedMemoryEnabled(true);
    }
    Info infoW = new Linker(worker).link(MA, "m_qr", 2, List.of("int", "int"), List.of("int"));
    Info infoE = new Linker(eager).link(MA, "m_qr", 2, List.of("int", "int"), List.of("int"));
    // Steady-state methodology. Production fibers are reused by the
    // scheduler; a fresh fiber per drive would charge ~4.5KB of bank and
    // frame setup per iteration and swamp the per-call signal, so each
    // side re-drives one fiber (fuel, state, entry, args and stop frame
    // restaged; only clean DONEs are reused). The worker's carrier and
    // guard cell are designed to be scalar-replaced by C2/Graal escape
    // analysis, which only engages once the call chain is C2-compiled, so
    // the warmup runs at the established execution-check scale (tens of
    // thousands of iterations) and the measurement additionally waits for
    // the JIT queue to go quiet. The bounds below are unchanged.
    Fiber fW = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    Fiber fE = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    for (int i = 0; i < 100000; i++) {
      redrive(fW, infoW, 50L, 7L);
      redrive(fE, infoE, 50L, 7L);
    }
    awaitJitQuiet();
    com.sun.management.ThreadMXBean allocated = (com.sun.management.ThreadMXBean) mx;
    long tid = Thread.currentThread().threadId();
    long beforeW = allocated.getThreadAllocatedBytes(tid);
    for (int i = 0; i < 1000; i++) {
      redrive(fW, infoW, 50L, 7L);
    }
    long deltaW = allocated.getThreadAllocatedBytes(tid) - beforeW;
    long beforeE = allocated.getThreadAllocatedBytes(tid);
    for (int i = 0; i < 1000; i++) {
      redrive(fE, infoE, 50L, 7L);
    }
    long deltaE = allocated.getThreadAllocatedBytes(tid) - beforeE;
    System.out.println("w23-alloc-bytes-per-1000-iters worker=" + deltaW + " eager=" + deltaE);
    check("w23-alloc-bounded", deltaW < 4L * 1024L * 1024L, deltaW + " bytes for 1000 iters");
    check("w23-alloc-no-regression", deltaW <= deltaE,
        "worker=" + deltaW + " eager=" + deltaE);
  }

  private static long drive(Info info, long x, long y) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = x;
    f.w[1] = y;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("drive: " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  /**
   * Re-drive a fiber that previously ran to a clean {@code DONE} for one
   * more call of the same entry. Restages fuel, state, entry, args and a
   * fresh stop frame on the already-mounted banks, so the measured region
   * charges only the per-call path (stop frame plus worker/eager traffic),
   * not fiber setup. Anything but {@code DONE} fails loudly instead of
   * carrying fault state into the next drive.
   */
  private static long redrive(Fiber f, Info info, long x, long y) throws Exception {
    f.fuel = Abi.DEFAULT_FUEL;
    f.state = ghcjvm.rts.FiberState.RUNNING;
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = x;
    f.w[1] = y;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("redrive: " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  /**
   * Bounded wait for JIT compilation activity to settle before measuring
   * allocation. The C2 queue drains asynchronously, so a fixed warmup
   * count alone cannot guarantee the steady-state shape the allocation
   * bounds assume; this polls the compilation bean until its clock stops
   * (or a cap trips) instead of assuming a wall-clock duration. Best
   * effort: on any unsupported bean or interruption the measurement
   * proceeds on the warmup alone.
   */
  private static void awaitJitQuiet() {
    java.lang.management.CompilationMXBean comp =
        ManagementFactory.getCompilationMXBean();
    if (comp == null || !comp.isCompilationTimeMonitoringSupported()) {
      return;
    }
    long last = comp.getTotalCompilationTime();
    if (last < 0) {
      return;
    }
    int quiet = 0;
    for (int i = 0; i < 100 && quiet < 5; i++) {
      try {
        Thread.sleep(50);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        return;
      }
      long now = comp.getTotalCompilationTime();
      if (now == last) {
        quiet++;
      } else {
        quiet = 0;
        last = now;
      }
    }
  }

  private static void check(String label, boolean condition, Object detail) {
    checks++;
    if (condition) {
      System.out.println("PASS w23: " + label);
    } else {
      FAILURES.add(label);
      System.err.println("FAIL " + label + ": " + detail);
    }
  }
}
