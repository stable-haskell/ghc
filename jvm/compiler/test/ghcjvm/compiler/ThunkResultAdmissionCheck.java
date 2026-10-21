// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * D-048 input hardening, not an UPDATE ABI change or a native observation.
 * A returning heap thunk must produce the one reference consumed by UPDATE.
 * Native GHC excludes ordinary unlifted heap thunks (Core.hs:491-493;
 * CoreToStg/Prep.hs:2192-2211; StgToCmm/Closure.hs:231, pinned 2c2ebfa8).
 * Word-returning functions and joins are different, legal shapes.
 *
 * <p>Every hand-shaped, explicitly labelled document goes through Reader
 * before Admission. Reader failures and Inconsistent are errors, never an
 * expected refusal. Each scalar negative has a boxed-constructor twin with
 * the same operation, update flag, location and metadata. Missing or falsely
 * lifted type_reps cannot hide the actual terminal result. No generated
 * class, GHC fixture, native output or runtime thunk is fabricated here.
 *
 * <p>Source-only, UNRUN. The original 147 checks were prepared against
 * pre-fix Admission; neither parent-RED nor corrected-GREEN has been executed.
 */
public final class ThunkResultAdmissionCheck {
  private ThunkResultAdmissionCheck() {}

  private static final String MODULE = "ThunkResultAdmission";
  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private record Payload(String name, String rep, Map<String, Object> body) {}

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static Map<String, Object> global(String entity, String ns, String name) {
    return Map.of("entity", entity, "unit", "main", "module", MODULE, "ns", ns, "name", name);
  }

  private static Map<String, Object> local(String name, int ordinal) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", ordinal);
  }

  private static Map<String, Object> variable(Map<String, Object> id) {
    return Map.of("var", id);
  }

  private static Map<String, Object> number(String rep, String value) {
    return Map.of("l", "number", "type", rep, "value", value);
  }

  private static Map<String, Object> bits(String rep, String value) {
    return Map.of("l", rep, "bits", value);
  }

  private static Map<String, Object> literal(Map<String, Object> value) {
    return Map.of("e", "lit", "lit", value);
  }

  private static Map<String, Object> operation(String name, List<?> args, List<String> results) {
    return Map.of("e", "op", "op", Map.of("k", "primop", "name", name),
        "args", args, "result_reps", results);
  }

  private static Map<String, Object> call(Map<String, Object> id, List<?> args) {
    return Map.of("e", "app", "fun", id, "args", args);
  }

  private static Map<String, Object> closure(String update, List<?> args,
      Map<String, Object> body, List<String> result) {
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "closure");
    rhs.put("update", update);
    rhs.put("ccs", "dont-care");
    rhs.put("args", args);
    rhs.put("free", List.of());
    rhs.put("body", body);
    if (result != null) {
      rhs.put("type_reps", result);
    }
    return rhs;
  }

  private static Map<String, Object> top(String name, Map<String, Object> rhs) {
    return Map.of("binder", Map.of("id", global("binding", "v", name),
        "reps", List.of("lifted"), "exported", true), "rhs", rhs);
  }

  private static Map<String, Object> voidFormal() {
    // A real formal with zero physical lanes is still an argument, not a thunk.
    return Map.of("id", local("s", 0), "reps", List.of());
  }

  private static Map<String, Object> constructor(String name, List<String> fields, boolean tuple) {
    Map<String, Object> con = new LinkedHashMap<>();
    con.put("id", global("constructor", "d", name));
    con.put("tycon", global("tycon", "t", name + "Type"));
    con.put("tag", 1);
    con.put("rep_arity", fields.size());
    if (tuple) {
      con.put("unboxed", "tuple");
    } else {
      con.put("field_reps", fields);
    }
    return con;
  }

  private static Doc read(List<Map<String, Object>> binds,
      List<Map<String, Object>> constructors, boolean recursiveEntry) throws Exception {
    List<Object> groups = new ArrayList<>();
    for (int n = 0; n < binds.size(); n++) {
      groups.add(Map.of("kind", "bind", "rec", recursiveEntry && n == binds.size() - 1,
          "binds", List.of(binds.get(n))));
    }
    List<Object> tycons = new ArrayList<>();
    for (Map<String, Object> con : constructors) {
      tycons.add(Map.of("id", con.get("tycon"), "constructors",
          List.of(Map.of("id", con.get("id"), "tag", 1))));
    }
    Map<String, Object> doc = new LinkedHashMap<>();
    doc.put("format", "jstg");
    doc.put("version", "2.2-draft");
    doc.put("profile", Map.of("jstg_abi", "jstg-2.2-draft", "machine_model", "jvm64",
        "word_bits", 64, "profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14"));
    doc.put("producer", Map.of("frontend", "hand-shaped D048 admission check", "ghc", "synthetic"));
    doc.put("module", Map.of("unit", "main", "name", MODULE));
    doc.put("opt", "-O0");
    doc.put("opt_flags", List.of());
    doc.put("requires", List.of());
    doc.put("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of()));
    doc.put("bindings", groups);
    doc.put("constructors", constructors);
    doc.put("tycons", tycons);
    doc.put("externals", List.of());
    return Reader.read(Json.render(doc).getBytes(StandardCharsets.UTF_8));
  }

  private static String refusal(Doc doc) {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Bind entry = null;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          if ("entry".equals(bind.binder().id().name())) {
            entry = bind;
          } else {
            String problem = admission.admitBind(doc, bind).refusal();
            if (problem != null) {
              throw new AssertionError("invalid supporting binding: " + problem);
            }
          }
        }
      }
    }
    if (entry == null) {
      throw new AssertionError("fixture has no entry binding");
    }
    return admission.admitBind(doc, entry).refusal();
  }

  private static Doc heap(String update, List<String> result, boolean nested,
      Map<String, Object> body, List<Map<String, Object>> cons,
      List<Map<String, Object>> prefix, boolean recursive) throws Exception {
    Map<String, Object> rhs = closure(update, List.of(), body, result);
    Map<String, Object> entry;
    if (nested) {
      if (recursive) {
        rhs.put("free", List.of(local("t", 0)));
      }
      Map<String, Object> bind = Map.of("binder",
          Map.of("id", local("t", 0), "reps", List.of("lifted")), "rhs", rhs);
      Map<String, Object> let = Map.of("e", "let", "rec", recursive,
          "binds", List.of(bind), "body", call(local("t", 0), List.of()));
      entry = top("entry", closure("reentrant", List.of(voidFormal()), let, List.of("lifted")));
    } else {
      entry = top("entry", rhs);
    }
    List<Map<String, Object>> binds = new ArrayList<>(prefix);
    binds.add(entry);
    return read(binds, cons, recursive && !nested);
  }

  private static Map<String, Object> boxed(Payload payload) {
    // Evaluate the identical scalar body, then return a real boxed constructor.
    Map<String, Object> value = local("value", 0);
    Map<String, Object> con = Map.of("e", "con", "con", global("constructor", "d", "Box"),
        "args", List.of(variable(value)), "arg_reps", List.of());
    return Map.of("e", "case", "scrut", payload.body(),
        "binder", Map.of("id", value, "reps", List.of(payload.rep())),
        "alt_type", Map.of("t", "prim", "rep", payload.rep()),
        "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(), "rhs", con)));
  }

  private static List<Payload> payloads() {
    List<Payload> cases = new ArrayList<>();
    String[] reps = {"int", "word", "float", "double"};
    String[] ops = {"+#", "plusWord#", "plusFloat#", "+##"};
    for (int i = 0; i < reps.length; i++) {
      String rep = reps[i];
      Map<String, Object> one = switch (rep) {
        case "float" -> bits(rep, "3f800000");
        case "double" -> bits(rep, "3ff0000000000000");
        default -> number(rep, "1");
      };
      cases.add(new Payload("literal-" + rep, rep, literal(one)));
      cases.add(new Payload("operation-" + rep, rep,
          operation(ops[i], List.of(Map.of("lit", one), Map.of("lit", one)), List.of(rep))));
    }
    return cases;
  }

  private static void heapResults() throws Exception {
    for (Payload payload : payloads()) {
      for (String update : List.of("updatable", "single-entry")) {
        for (boolean nested : new boolean[] {false, true}) {
          for (boolean absent : new boolean[] {false, true}) {
            List<String> metadata = absent ? null : List.of("lifted");
            String tag = payload.name() + " " + update + (nested ? " local" : " top")
                + (absent ? " absent-metadata" : " lifted-metadata");
            String legal = refusal(heap(update, metadata, nested, boxed(payload),
                List.of(constructor("Box", List.of(payload.rep()), false)), List.of(), false));
            check(tag + " boxed twin admits", legal == null, String.valueOf(legal));
            String invalid = refusal(heap(update, metadata, nested, payload.body(),
                List.of(), List.of(), false));
            check(tag + " scalar heap thunk refuses", invalid != null, "unexpected admission");
          }
        }
      }
    }
  }

  private static void functionsAndJoin() throws Exception {
    for (Payload payload : payloads()) {
      Map<String, Object> function = top("entry", closure("reentrant", List.of(voidFormal()),
          payload.body(), List.of(payload.rep())));
      check(payload.name() + " Void-only FUNCTION admits",
          refusal(read(List.of(function), List.of(), false)) == null, "function refused");
    }
    Map<String, Object> x = local("x", 0);
    Map<String, Object> wordFunction = top("entry", closure("reentrant",
        List.of(Map.of("id", x, "reps", List.of("int")), voidFormal()),
        operation("+#", List.of(variable(x), Map.of("lit", number("int", "1"))), List.of("int")),
        List.of("int")));
    check("word FUNCTION with value and Void formals admits",
        refusal(read(List.of(wordFunction), List.of(), false)) == null, "word function refused");
    Map<String, Object> pair = Map.of("e", "con", "con", global("constructor", "d", "Pair"),
        "args", List.of(Map.of("lit", number("int", "7")), Map.of("lit", number("word", "9"))),
        "arg_reps", List.of());
    Map<String, Object> function = top("entry", closure("reentrant", List.of(voidFormal()),
        pair, List.of("int", "word")));
    check("unboxed tuple FUNCTION admits", refusal(read(List.of(function),
        List.of(constructor("Pair", List.of("int", "word"), true)), false)) == null, "tuple refused");
    Map<String, Object> join = Map.of("binder", Map.of("id", local("j", 0), "reps", List.of("lifted")),
        "rhs", closure("jumped-to", List.of(), literal(number("int", "7")), List.of("int")));
    Map<String, Object> body = Map.of("e", "let-no-escape", "rec", false,
        "binds", List.of(join), "body", call(local("j", 0), List.of()));
    check("zero-argument word join admits", refusal(read(List.of(top("entry",
        closure("reentrant", List.of(voidFormal()), body, List.of("int")))), List.of(), false)) == null,
        "join refused");
  }

  private static void nonReturning() throws Exception {
    Map<String, Object> failure = top("failure", Map.of("kind", "con", "ccs", "dont-care",
        "con", global("constructor", "d", "Failure"), "args", List.of()));
    Map<String, Object> bottom = closure("reentrant",
        List.of(Map.of("id", local("n", 0), "reps", List.of("int"))),
        operation("raise#", List.of(variable(global("binding", "v", "failure"))), List.of("int")),
        List.of("int"));
    bottom.put("dead_end", true);
    for (String update : List.of("updatable", "single-entry")) {
      for (boolean nested : new boolean[] {false, true}) {
        String tag = update + (nested ? " local" : " top");
        check(tag + " saturated non-returning word FUNCTION tail admits", refusal(heap(update,
            List.of("lifted"), nested, call(global("binding", "v", "bottom"),
                List.of(Map.of("lit", number("int", "0")))),
            List.of(constructor("Failure", List.of(), false)),
            List.of(failure, top("bottom", bottom)), false)) == null, "bottom tail refused");
        Map<String, Object> self = nested ? local("t", 0) : global("binding", "v", "entry");
        check(tag + " recursive reference-result thunk admits", refusal(heap(update,
            List.of("lifted"), nested, call(self, List.of()), List.of(), List.of(), true)) == null,
            "recursive thunk refused");
      }
    }
  }

  private static Map<String, Object> defaultTail(Map<String, Object> tail) {
    return Map.of("e", "case", "scrut", literal(number("int", "1")),
        "binder", Map.of("id", local("n", 0), "reps", List.of("int")),
        "alt_type", Map.of("t", "prim", "rep", "int"),
        "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(), "rhs", tail)));
  }

  private static Doc tokenHeap(Map<String, Object> body, List<Map<String, Object>> cons,
      List<Map<String, Object>> prefix) throws Exception {
    Map<String, Object> rhs = closure("updatable", List.of(), body, List.of("lifted"));
    rhs.put("free", List.of(local("s", 0)));
    Map<String, Object> bind = Map.of("binder",
        Map.of("id", local("t", 0), "reps", List.of("lifted")), "rhs", rhs);
    Map<String, Object> let = Map.of("e", "let", "rec", false,
        "binds", List.of(bind), "body", call(local("t", 0), List.of()));
    List<Map<String, Object>> binds = new ArrayList<>(prefix);
    binds.add(top("entry", closure("reentrant", List.of(voidFormal()), let, List.of("lifted"))));
    return read(binds, cons, false);
  }

  private static void partialGuardBoundaries() throws Exception {
    Map<String, Object> scalar = literal(number("int", "1"));
    Map<String, Object> unit = Map.of("e", "con", "con", global("constructor", "d", "Unit"),
        "args", List.of(), "arg_reps", List.of());
    List<Map<String, Object>> cons = List.of(constructor("Unit", List.of(), false));
    Map<String, Object> unusedFunction = Map.of("binder",
        Map.of("id", local("u", 0), "reps", List.of("lifted")), "rhs",
        closure("reentrant", List.of(voidFormal()), scalar, List.of("int")));
    Map<String, Object> wrapped = Map.of("e", "let", "rec", false,
        "binds", List.of(unusedFunction), "body", scalar);
    check("transparent let scalar tail refuses", refusal(heap("updatable", null, false,
        wrapped, List.of(), List.of(), false)) != null, "scalar tail admitted");
    Map<String, Object> boxedLet = new LinkedHashMap<>(wrapped);
    boxedLet.put("body", unit);
    check("unused scalar function beside boxed tail admits", refusal(heap("updatable", null, false,
        boxedLet, cons, List.of(), false)) == null, "unused function treated as returned value");
    check("single DEFAULT scalar tail refuses", refusal(heap("updatable", null, false,
        defaultTail(scalar), List.of(), List.of(), false)) != null, "scalar tail admitted");
    check("single DEFAULT boxed tail admits", refusal(heap("updatable", null, false,
        defaultTail(unit), cons, List.of(), false)) == null, "boxed tail refused");
    Map<String, Object> unusedJoin = Map.of("binder",
        Map.of("id", local("j", 0), "reps", List.of("lifted")), "rhs",
        closure("jumped-to", List.of(), scalar, List.of("int")));
    Map<String, Object> withJoin = Map.of("e", "let-no-escape", "rec", false,
        "binds", List.of(unusedJoin), "body", unit);
    check("unused scalar join beside boxed tail admits", refusal(heap("updatable", null, false,
        withJoin, cons, List.of(), false)) == null, "unused join treated as returned value");
    Map<String, Object> multi = new LinkedHashMap<>(defaultTail(scalar));
    multi.put("alts", List.of(
        Map.of("con", Map.of("c", "default"), "binders", List.of(), "rhs", scalar),
        Map.of("con", Map.of("c", "lit", "lit", number("int", "0")),
            "binders", List.of(), "rhs", scalar)));
    check("multi-arm scalar case remains unproved", refusal(heap("updatable", null, false,
        multi, List.of(), List.of(), false)) == null, "partial boundary widened");
    check("address literal tail refuses", refusal(heap("single-entry", List.of("lifted"), false,
        literal(Map.of("l", "null-addr")), List.of(), List.of(), false)) != null, "address admitted");
    Map<String, Object> tuple = Map.of("e", "con", "con", global("constructor", "d", "Pair"),
        "args", List.of(Map.of("lit", number("int", "1")), Map.of("lit", number("word", "2"))),
        "arg_reps", List.of());
    check("unboxed tuple heap tail refuses", refusal(heap("updatable", null, false, tuple,
        List.of(constructor("Pair", List.of("int", "word"), true)), List.of(), false)) != null,
        "unboxed tuple admitted as boxed value");
    Map<String, Object> failure = top("failure", Map.of("kind", "con", "ccs", "dont-care",
        "con", global("constructor", "d", "Unit"), "args", List.of()));
    Map<String, Object> state = variable(local("s", 0));
    for (String name : List.of("raise#", "raiseIO#", "raiseUnderflow#", "raiseOverflow#",
        "raiseDivZero#", "retry#")) {
      List<Object> args = new ArrayList<>();
      if (name.equals("raise#") || name.equals("raiseIO#")) {
        args.add(variable(global("binding", "v", "failure")));
      }
      if (!name.equals("raise#")) {
        args.add(state);
      }
      check(name + " never-returning tail admits", refusal(tokenHeap(operation(name, args,
          List.of("word")), cons, List.of(failure))) == null, "non-returning tail refused");
    }
    Map<String, Object> action = top("action", closure("reentrant", List.of(voidFormal()),
        literal(number("word", "1")), List.of("word")));
    List<Object> actionArgs = List.of(variable(global("binding", "v", "action")), state);
    check("returning control-effect word tail refuses", refusal(tokenHeap(
        operation("atomically#", actionArgs, List.of("word")), List.of(), List.of(action))) != null,
        "isControlEffect incorrectly treated as non-returning");
    check("BOXED control-effect result remains unproved", refusal(tokenHeap(
        operation("atomically#", actionArgs, List.of("boxed")), List.of(), List.of(action))) == null,
        "unknown levity treated as proven non-lifted");
    check("unlifted allocation tail refuses", refusal(tokenHeap(operation("newByteArray#",
        List.of(Map.of("lit", number("int", "0")), state), List.of("unlifted")),
        List.of(), List.of())) != null, "unlifted reference admitted as lifted");
    check("zero-result tail refuses", refusal(tokenHeap(operation("touch#",
        List.of(variable(global("binding", "v", "failure")), state), List.of()),
        cons, List.of(failure))) != null, "void result admitted");
  }

  public static void main(String[] args) throws Exception {
    heapResults();
    functionsAndJoin();
    nonReturning();
    partialGuardBoundaries();
    System.out.println("thunk-result-admission " + checks + " checks failures " + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      throw new AssertionError(FAILURES.toString());
    }
  }
}
