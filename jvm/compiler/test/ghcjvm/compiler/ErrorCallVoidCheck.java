// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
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
import java.util.List;
import java.util.Map;

/**
 * App-level void-arity regression for the ka5 blocker shape (Goal 0024): a
 * KNOWN 2-formal lifted function applied to 3 actuals [lifted, lifted,
 * trailing VOID] in case-scrutinee position, the result cased as an unboxed
 * 1-tuple (MkSolo#) and the unwrapped function value applied. Real instance:
 * {@code GHC.Internal.Stack.withFrozenCallStack} applied to
 * {@code [stkThunk, localFn, realWorld#]} inside
 * {@code errorCallWithCallStackException} (formals {@code [$dIP, eta]},
 * returns lifted).
 *
 * <p>The JSTG documents below are HAND-SHAPED fixtures (producer labelled
 * accordingly): never FE output, never compiled Haskell. The real-Haskell leg
 * (pinned-GHC native capture plus FE export of
 * {@code tests/primops/fixtures/ErrorCallVoidSlice.hs}) lives as evidence
 * outside the tree. The shared Codegen delta (single-VOID surplus to
 * void-enter marker) is coordinator-owned; this check asserts the compiled
 * shape executes with the entered result and an empty explicit stack, and
 * that different void shapes still refuse.
 */
public final class ErrorCallVoidCheck {
  private ErrorCallVoidCheck() {}
  private static int checks;

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("error-call-void-");
    Info entry = entry(compile(work, document("AVcase", "single-void")), "AVcase");
    execute("app-void case", entry, 32, 107);
    refused("double-void surplus still refuses", work, "AVdouble", "double-void");
    refused("void actual in lifted-formal position still refuses", work, "AVformal", "void-formal");
    System.out.println("ErrorCallVoidCheck: " + checks + " checks passed");
  }

  private static Map<String, Object> id(String module, String name) {
    return module == null ? Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0)
        : Map.of("entity", "binding", "unit", "main", "module", module, "ns", "v", "name", name);
  }
  private static Map<String, Object> var(String name) { return Map.of("var", id(null, name)); }
  private static Map<String, Object> binder(String name, List<String> reps) { return Map.of("id", id(null, name), "reps", reps); }
  private static Map<String, Object> app(Map<String, Object> fun, List<?> args) { return Map.of("e", "app", "fun", fun, "args", args); }
  private static Map<String, Object> soloCon() {
    return Map.of("entity", "constructor", "unit", "ghc-internal", "module", "GHC.Internal.Types", "ns", "d", "name", "MkSolo#");
  }
  private static Map<String, Object> binding(String module, String name, List<?> formals, Object body, Object results) {
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(), "args", formals, "body", body));
    if (results != null) { rhs.put("type_reps", results); }
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of("binder",
        Map.of("id", id(module, name), "reps", List.of("lifted"), "exported", true), "rhs", rhs)));
  }

  /**
   * Shapes: {@code single-void} is the exact ka5 call (2 lifted formals, 3
   * actuals, trailing VOID); {@code double-void} adds a second trailing VOID;
   * {@code void-formal} puts the VOID in a lifted-formal position.
   */
  private static Map<String, Object> document(String module, String shape) {
    List<Object> entryFormals;
    List<Object> actuals;
    switch (shape) {
      case "single-void" -> {
        entryFormals = List.of(binder("a", List.of("lifted")), binder("b", List.of("lifted")), binder("s", List.of()));
        actuals = List.of(var("a"), var("b"), var("s"));
      }
      case "double-void" -> {
        entryFormals = List.of(binder("a", List.of("lifted")), binder("b", List.of("lifted")), binder("s", List.of()), binder("t", List.of()));
        actuals = List.of(var("a"), var("b"), var("s"), var("t"));
      }
      case "void-formal" -> {
        entryFormals = List.of(binder("a", List.of("lifted")), binder("s", List.of()), binder("b", List.of("lifted")));
        actuals = List.of(var("a"), var("s"), var("b"));
      }
      default -> throw new IllegalArgumentException(shape);
    }
    Object body = Map.of("e", "case", "scrut", app(id(module, "pick"), actuals), "binder", binder("wild", List.of("lifted")),
        "alt_type", Map.of("t", "multi", "arity", 1), "alts", List.of(Map.of("con", Map.of("c", "data", "con", soloCon()),
            "binders", List.of(binder("f", List.of("lifted"))), "rhs", app(id(null, "f"), List.of(var("a"))))));
    List<Object> bindings = List.of(binding(module, "pick",
        List.of(binder("d1", List.of("lifted")), binder("d2", List.of("lifted"))), app(id(null, "d2"), List.of()), List.of("lifted")),
        binding(module, "entry", entryFormals, body, List.of("int")));
    Map<String, Object> soloTycon =
        Map.of("entity", "tycon", "unit", "ghc-internal", "module", "GHC.Internal.Types", "ns", "t", "name", "Solo#");
    List<Object> constructors = List.of(Map.of("id", soloCon(), "rep_arity", 1, "tag", 1, "tycon", soloTycon, "unboxed", "tuple"));
    List<Object> tycons = List.of(Map.of("id", soloTycon, "constructors", List.of(Map.of("id", soloCon(), "tag", 1))));
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"), Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "hand-shaped-fixture", "frontend", "error-call-void-node-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())), Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings), Map.entry("constructors", constructors), Map.entry("tycons", tycons), Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, Map<String, Object> doc) throws Exception {
    Path path = work.resolve(((String) Json.obj(doc.get("module"), "module").get("name")) + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static Info entry(Map<String, byte[]> files, String module) throws Exception {
    return new Linker(files).link(module, "entry", 3, List.of("lifted", "lifted"), List.of("int"));
  }

  private static void execute(String name, Info entry, int limit, long expected) {
    Object payload = new Object(); List<String> order = new ArrayList<>();
    RefApply fun = new RefApply(payload, order); VoidStage stage = new VoidStage(fun, order);
    Fiber f = new Fiber(1000, limit, true); f.pushInfo(Stop.frame(1, 0));
    f.r[0] = payload; f.r[1] = stage.self; f.next = entry;
    int status = Dispatcher.run(f);
    check(name + " returns entered result status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE && f.w[0] == expected);
    check(name + " enters VOID then applies unwrapped value", order.equals(List.of("void", "ref")));
    check(name + " void stage and ref apply each run once", stage.calls == 1 && fun.calls == 1);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void refused(String name, Path work, String module, String shape) throws Exception {
    Map<String, byte[]> files;
    try {
      files = compile(work, document(module, shape));
    } catch (Admission.Inconsistent | Codegen.Failure | Json.Refused e) {
      check(name + " (" + e.getClass().getSimpleName() + ")", true);
      return;
    }
    boolean found = false;
    for (var file : files.entrySet()) {
      if (!file.getKey().endsWith(".link.json")) { continue; }
      Map<String, Object> manifest = Json.obj(Json.parse(file.getValue()), "manifest");
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        if (Json.obj(item.get("id"), "id").get("name").equals("entry")) { found |= item.get("kind").equals("refused"); }
      }
    }
    check(name + " remains refused", found);
  }

  private static final class VoidStage extends Code {
    private final RefApply next; private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "void-stage", 0, 0, 1, 0, 0);
    VoidStage(RefApply next, List<String> order) { this.next = next; this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++; order.add("void"); f.r[0] = next.self; return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static final class RefApply extends Code {
    private final Object payload; private final List<String> order; int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "ref-apply", 0, 1, 1, 0, 0);
    RefApply(Object payload, List<String> order) { this.payload = payload; this.order = order; }
    @Override public int run(int label, Fiber f) {
      calls++;
      if (f.r[0] != payload) { return f.fault("REF apply received wrong payload/application order"); }
      order.add("ref"); f.w[0] = 107L; f.r[0] = null; return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static void check(String name, boolean condition) {
    if (!condition) { throw new AssertionError(name); }
    checks++; System.out.println("PASS " + name);
  }
}
