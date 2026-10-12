// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Focused mixed-unit compiler checks. Run through scripts/jvm_sandbox.py. */
public final class MixedUnitCheck {
  private MixedUnitCheck() {}

  private static int checks;

  @FunctionalInterface
  private interface Checked {
    void run() throws Exception;
  }

  private static void check(String name, Checked body) throws Exception {
    body.run();
    checks++;
    System.out.println("ok " + name);
  }

  private static Map<String, Object> object(Object value) throws Json.Refused {
    return Json.obj(value, "test object");
  }

  private static List<Object> array(Object value) throws Json.Refused {
    return Json.arr(value, "test array");
  }

  private static Map<String, Object> copy(Map<String, Object> doc) throws Json.Refused {
    return object(mutable(doc));
  }

  private static Object mutable(Object value) throws Json.Refused {
    if (value instanceof Map<?, ?>) {
      Map<String, Object> copy = new LinkedHashMap<>();
      for (var entry : object(value).entrySet()) {
        copy.put(entry.getKey(), mutable(entry.getValue()));
      }
      return copy;
    }
    if (value instanceof List<?>) {
      List<Object> copy = new ArrayList<>();
      for (Object child : array(value)) {
        copy.add(mutable(child));
      }
      return copy;
    }
    return value;
  }

  private static Map<String, Object> global(String unit, String module, String name) {
    return Map.of("entity", "binding", "unit", unit, "module", module, "ns", "v", "name", name);
  }

  private static Map<String, Object> local(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> variable(Map<String, Object> id) {
    return Map.of("var", id);
  }

  private static Map<String, Object> number(int n) {
    return Map.of("lit", Map.of("l", "number", "type", "int", "value", Integer.toString(n)));
  }

  private static Map<String, Object> app(Map<String, Object> fun, List<?> args) {
    return Map.of("e", "app", "fun", fun, "args", args);
  }

  private static Map<String, Object> entry(Map<String, Object> doc) throws Json.Refused {
    return object(array(object(array(doc.get("bindings")).getFirst()).get("binds")).getFirst());
  }

  private static void body(Map<String, Object> doc, Object body) throws Json.Refused {
    object(entry(doc).get("rhs")).put("body", body);
  }

  private static void external(Map<String, Object> doc, Map<String, Object> id, int arity) throws Json.Refused {
    array(doc.get("externals")).add(Map.of("id", id, "arity", arity, "lf", "function",
        "details", "other", "reps", List.of("lifted")));
  }

  private static Map<String, Object> applyValue(Object value, List<?> args) {
    return Map.of("e", "case", "scrut", value,
        "binder", Map.of("id", local("p"), "reps", List.of("lifted")),
        "alt_type", Map.of("t", "poly"),
        "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
            "rhs", app(local("p"), args))));
  }

  private static Map<String, byte[]> compile(List<Map<String, Object>> docs) throws Exception {
    Path dir = Files.createTempDirectory("mixed-unit-check-");
    try {
      List<Path> paths = new ArrayList<>();
      for (int i = 0; i < docs.size(); i++) {
        Path path = dir.resolve("doc" + i + ".jstg.json");
        Files.writeString(path, Json.render(docs.get(i)), StandardCharsets.UTF_8);
        paths.add(path);
      }
      return Main.compile(paths);
    } finally {
      try (var paths = Files.walk(dir)) {
        for (Path path : paths.sorted(Comparator.reverseOrder()).toList()) {
          Files.delete(path);
        }
      }
    }
  }

  private static long run(List<Map<String, Object>> docs, int input) throws Exception {
    Linker linker = new Linker(compile(docs));
    Info info = linker.link("MixedMain", "entry", 1, List.of("int"), List.of("int"));
    Fiber fiber = new Fiber(1000, 1000, true);
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("cannot reserve STOP");
    }
    fiber.pushInfo(Stop.frame(1, 0));
    fiber.w[0] = input;
    fiber.next = info;
    int status = Dispatcher.run(fiber);
    if (status != Abi.DONE) {
      throw new AssertionError("dispatch status " + status + ": " + fiber.faultMessage());
    }
    return fiber.w[0];
  }

  private static void result(List<Map<String, Object>> docs, int input, long expected) throws Exception {
    long actual = run(docs, input);
    if (actual != expected) {
      throw new AssertionError("expected " + expected + ", got " + actual);
    }
  }

  private static void compileRefusal(List<Map<String, Object>> docs, String diagnostic) throws Exception {
    try {
      compile(docs);
    } catch (Json.Refused | Admission.Inconsistent | Codegen.Failure e) {
      if (!e.getMessage().contains(diagnostic)) {
        throw new AssertionError("expected " + diagnostic + ", got " + e.getMessage(), e);
      }
      return;
    }
    throw new AssertionError("expected compile refusal: " + diagnostic);
  }

  private static void linkRefusal(List<Map<String, Object>> docs, String diagnostic) throws Exception {
    try {
      new Linker(compile(docs)).link("MixedMain", "entry", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused e) {
      if (!e.getMessage().contains(diagnostic)) {
        throw new AssertionError("expected " + diagnostic + ", got " + e.getMessage(), e);
      }
      return;
    }
    throw new AssertionError("expected link refusal: " + diagnostic);
  }

  private static void renameUnit(Object value, String from, String to) throws Json.Refused {
    if (value instanceof Map<?, ?>) {
      Map<String, Object> map = object(value);
      if (from.equals(map.get("unit"))) {
        map.put("unit", to);
      }
      for (Object child : map.values()) {
        renameUnit(child, from, to);
      }
    } else if (value instanceof List<?>) {
      for (Object child : array(value)) {
        renameUnit(child, from, to);
      }
    }
  }

  private static Map<String, Object> empty(Map<String, Object> template, String unit, String module)
      throws Json.Refused {
    Map<String, Object> doc = copy(template);
    doc.put("module", Map.of("unit", unit, "name", module));
    doc.put("bindings", List.of());
    doc.put("externals", List.of());
    doc.put("constructors", List.of());
    doc.put("tycons", List.of());
    doc.put("interface", Map.of("hash", "0".repeat(32), "imports", List.of()));
    return doc;
  }

  private static void constructorWorker(Map<String, Object> caller, Map<String, Object> owner,
      int callerTag, int ownerTag, boolean supplied) throws Exception {
    Map<String, Object> con = Map.of("entity", "constructor", "unit", "library",
        "module", "MixedLibrary", "ns", "d", "name", "Only");
    Map<String, Object> tycon = Map.of("entity", "tycon", "unit", "library",
        "module", "MixedLibrary", "ns", "t", "name", "OnlyType");
    caller.put("constructors", List.of(Map.of("id", con, "tycon", tycon,
        "tag", callerTag, "rep_arity", 0, "field_reps", List.of())));
    owner.put("constructors", List.of(Map.of("id", con, "tycon", tycon,
        "tag", ownerTag, "rep_arity", 0, "field_reps", List.of())));
    caller.put("tycons", List.of(Map.of("id", tycon, "constructors", List.of(Map.of("id", con, "tag", callerTag)))));
    owner.put("tycons", List.of(Map.of("id", tycon, "constructors", List.of(Map.of("id", con, "tag", ownerTag)))));
    Map<String, Object> worker = global("library", "MixedLibrary", "Only");
    array(owner.get("bindings")).add(Map.of("kind", "bind", "rec", false,
        "binds", List.of(Map.of("binder", Map.of("id", worker, "reps", List.of("lifted"), "exported", true),
            "rhs", Map.of("kind", "con", "ccs", "dont-care", "con", con, "args", List.of())))));
    caller.put("externals", List.of(Map.of("id", worker, "arity", 0, "lf", "constructor",
        "details", "con-worker", "reps", List.of("lifted"))));
    body(caller, Map.of("e", "case", "scrut", app(worker, List.of()),
        "binder", Map.of("id", local("c"), "reps", List.of("lifted")),
        "alt_type", Map.of("t", "poly"),
        "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
            "rhs", app(local("n"), List.of())))));
    List<Map<String, Object>> docs = supplied ? List.of(caller, owner) : List.of(caller);
    if (supplied && callerTag != ownerTag) {
      compileRefusal(docs, "has tag");
    } else {
      result(docs, 41, 41);
    }
  }

  private static void constructorClash(Map<String, Object> caller, Map<String, Object> owner,
      String mismatch) throws Exception {
    Map<String, Object> con = Map.of("entity", "constructor", "unit", "library",
        "module", "MixedLibrary", "ns", "d", "name", "Box");
    Map<String, Object> callerType = Map.of("entity", "tycon", "unit", "library",
        "module", "MixedLibrary", "ns", "t", "name", "BoxType");
    Map<String, Object> ownerType = mismatch.equals("tycon")
        ? Map.of("entity", "tycon", "unit", "library", "module", "MixedLibrary", "ns", "t", "name", "NewBoxType")
        : callerType;
    String field = mismatch.equals("fields") || mismatch.equals("worker-value") ? "word" : "int";
    caller.put("constructors", List.of(Map.of("id", con, "tycon", callerType,
        "tag", 1, "rep_arity", 1, "field_reps", List.of(field))));
    List<String> ownerFields = mismatch.equals("arity") ? List.of() : List.of("int");
    owner.put("constructors", List.of(Map.of("id", con, "tycon", ownerType,
        "tag", 1, "rep_arity", ownerFields.size(), "field_reps", ownerFields)));
    caller.put("tycons", List.of(Map.of("id", callerType, "constructors", List.of(Map.of("id", con, "tag", 1)))));
    owner.put("tycons", List.of(Map.of("id", ownerType, "constructors", List.of(Map.of("id", con, "tag", 1)))));
    body(caller, Map.of("e", "case", "scrut", Map.of("e", "con", "con", con,
        "arg_reps", List.of(), "args", List.of(Map.of("lit", Map.of("l", "number", "type", field, "value", "1")))),
        "binder", Map.of("id", local("c"), "reps", List.of("lifted")), "alt_type", Map.of("t", "poly"),
        "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
            "rhs", app(local("n"), List.of())))));
    if (mismatch.equals("worker-value")) {
      Map<String, Object> worker = global("library", "MixedLibrary", "Box");
      caller.put("externals", List.of(Map.of("id", worker, "arity", 1, "lf", "function",
          "details", "con-worker", "reps", List.of("lifted"))));
      body(caller, Map.of("e", "case", "scrut", app(worker, List.of()),
          "binder", Map.of("id", local("c"), "reps", List.of("lifted")), "alt_type", Map.of("t", "poly"),
          "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
              "rhs", app(local("n"), List.of())))));
      array(owner.get("bindings")).add(Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of(
          "binder", Map.of("id", worker, "reps", List.of("lifted"), "exported", true),
          "rhs", Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(),
              "args", List.of(Map.of("id", local("x"), "reps", List.of("int"))), "type_reps", List.of("lifted"),
              "body", Map.of("e", "con", "con", con, "arg_reps", List.of(), "args", List.of(variable(local("x")))))))));
    }
    compileRefusal(List.of(caller, owner), mismatch.equals("tycon") ? "belongs to" : "field representations");
  }

  public static void main(String[] args) throws Exception {
    Path fixtures = Path.of(args[0]);
    Map<String, Object> main = object(Json.parse(Files.readAllBytes(fixtures.resolve("MixedMain.jstg.json"))));
    Map<String, Object> library = object(Json.parse(Files.readAllBytes(fixtures.resolve("MixedLibrary.jstg.json"))));
    check("mixed-unit-direct", () -> result(List.of(main, library), 41, 42));
    if (args.length > 1 && args[1].equals("--smoke")) {
      return;
    }
    check("mixed-unit-function-value", () -> {
      Map<String, Object> caller = copy(main);
      body(caller, applyValue(app(global("library", "MixedLibrary", "inc"), List.of()),
          List.of(variable(local("n")))));
      result(List.of(caller, library), 41, 42);
    });
    check("mixed-unit-undersaturated", () -> {
      Map<String, Object> caller = copy(main);
      Map<String, Object> add = global("library", "MixedLibrary", "add");
      external(caller, add, 2);
      body(caller, applyValue(app(add, List.of(variable(local("n")))), List.of(number(5))));
      result(List.of(caller, library), 41, 46);
    });
    check("mixed-unit-oversaturated", () -> {
      Map<String, Object> caller = copy(main);
      Map<String, Object> make = global("library", "MixedLibrary", "makeAdder");
      external(caller, make, 1);
      body(caller, app(make, List.of(variable(local("n")), number(5))));
      result(List.of(caller, library), 41, 46);
    });
    check("mixed-unit-void-formal", () -> {
      Map<String, Object> caller = copy(main);
      Map<String, Object> fun = global("library", "MixedLibrary", "voidFirst");
      external(caller, fun, 2);
      Map<String, Object> token = global("ghc-internal", "GHC.Internal.Prim", "void#");
      array(caller.get("externals")).add(Map.of("id", token, "arity", 0, "lf", "absent", "details", "other", "reps", List.of()));
      body(caller, app(fun, List.of(variable(token), variable(local("n")))));
      result(List.of(caller, library), 41, 41);
    });
    check("mixed-unit-void-undersaturated", () -> {
      Map<String, Object> caller = copy(main);
      Map<String, Object> owner = copy(library);
      Map<String, Object> fun = global("library", "MixedLibrary", "voidFirst");
      external(caller, fun, 2);
      Map<String, Object> token = global("ghc-internal", "GHC.Internal.Prim", "void#");
      array(caller.get("externals")).add(Map.of("id", token, "arity", 0, "lf", "absent", "details", "other", "reps", List.of()));
      body(caller, applyValue(app(fun, List.of(variable(token))), List.of(variable(local("n")))));
      result(List.of(caller, owner), 41, 41);
    });
    check("mixed-unit-void-json-refused", () -> {
      Map<String, Object> owner = copy(library);
      Map<String, Object> voidBind = object(array(object(array(owner.get("bindings")).get(2)).get("binds")).getFirst());
      object(array(object(voidBind.get("rhs")).get("args")).getFirst()).put("reps", List.of("void"));
      compileRefusal(List.of(main, owner), "unknown representation void");
    });
    for (String shape : List.of("wrong-unit", "namespace", "ordinal")) {
      check("mixed-unit-" + shape, () -> {
        Map<String, Object> caller = copy(main);
        Map<String, Object> id = object(object(object(entry(caller).get("rhs")).get("body")).get("fun"));
        switch (shape) {
          case "wrong-unit" -> id.put("unit", "wrong");
          case "namespace" -> id.put("ns", "d");
          case "ordinal" -> id.put("ord", 0);
          default -> throw new AssertionError(shape);
        }
        linkRefusal(List.of(caller, library), "refused");
      });
    }
    check("mixed-unit-missing-unit", () -> linkRefusal(List.of(main), "not in the program"));
    check("mixed-unit-unsupplied-function-value", () -> {
      Map<String, Object> caller = copy(main);
      body(caller, applyValue(app(global("library", "MixedLibrary", "inc"), List.of()), List.of(number(1))));
      linkRefusal(List.of(caller), "not in the program");
    });
    for (boolean undersaturated : List.of(false, true)) {
      check("mixed-unit-bad-prefix-" + undersaturated, () -> {
        Map<String, Object> caller = copy(main);
        Map<String, Object> fun = global("library", "MixedLibrary", undersaturated ? "add" : "inc");
        external(caller, fun, undersaturated ? 2 : 1);
        body(caller, app(fun, List.of(Map.of("lit", Map.of("l", "number", "type", "word", "value", "1")))));
        compileRefusal(List.of(caller, library), "passes representations");
      });
    }
    check("mixed-unit-bad-void-prefix", () -> {
      Map<String, Object> caller = copy(main);
      Map<String, Object> fun = global("library", "MixedLibrary", "voidFirst");
      external(caller, fun, 2);
      body(caller, app(fun, List.of(number(1))));
      compileRefusal(List.of(caller, library), "passes representations");
    });
    check("mixed-unit-bad-oversaturated-prefix", () -> {
      Map<String, Object> caller = copy(main);
      Map<String, Object> fun = global("library", "MixedLibrary", "makeAdder");
      external(caller, fun, 1);
      body(caller, app(fun, List.of(Map.of("lit", Map.of("l", "number", "type", "word", "value", "1")), number(5))));
      compileRefusal(List.of(caller, library), "passes representations");
    });
    check("mixed-unit-worker-owner-clash", () -> constructorWorker(copy(main), copy(library), 1, 2, true));
    check("mixed-unit-worker-exact-owner", () -> constructorWorker(copy(main), copy(library), 1, 1, true));
    check("mixed-unit-worker-descriptor-only", () -> constructorWorker(copy(main), copy(library), 1, 2, false));
    for (String mismatch : List.of("fields", "arity", "tycon", "worker-value")) {
      check("mixed-unit-constructor-" + mismatch, () -> constructorClash(copy(main), copy(library), mismatch));
    }
    check("mixed-unit-foreign-interface-not-compared", () -> {
      Map<String, Object> caller = copy(main);
      caller.put("interface", Map.of("hash", "0".repeat(32), "imports",
          List.of(Map.of("module", "MixedLibrary", "hash", "1".repeat(32)))));
      result(List.of(caller, library), 41, 42);
    });
    check("mixed-unit-same-unit-interface-clash", () -> {
      Map<String, Object> caller = copy(main);
      Map<String, Object> owner = copy(library);
      renameUnit(caller, "library", "main");
      renameUnit(owner, "library", "main");
      caller.put("interface", Map.of("hash", "0".repeat(32), "imports",
          List.of(Map.of("module", "MixedLibrary", "hash", "1".repeat(32)))));
      compileRefusal(List.of(caller, owner), "compiled against another version");
    });
    check("mixed-unit-duplicate-module", () -> compileRefusal(
        List.of(main, empty(main, "other", "MixedMain")), "given twice"));
    check("mixed-unit-emitted-entry-collision", () -> compileRefusal(
        List.of(empty(main, "u/A", "B"), empty(main, "u", "A.B")), "duplicate emitted entry"));
    System.out.println("mixed-unit-checks " + checks);
  }
}
