// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * {@code enabled_capabilities} data-label row (Goal 0028): the exact
 * label lowers to the calling fiber's scheduler's capability-count
 * cell address (per-scheduler fixed u32 LE in a read-only
 * automatic-lifetime copy; no host GHC RTS symbol, no hardcoded
 * count, no closeable-arena leak). Observed shape: {@code
 * readWord32OffAddr# enabled_capabilities 0 void#} in {@code
 * eventManager} / {@code ioManagerCapabilitiesChanged2}.
 *
 * <p>The JSTG documents below are HAND-SHAPED fixtures (producer
 * labelled accordingly): never FE output, never compiled Haskell.
 * This check executes the read on 1-cap and 4-cap schedulers and
 * asserts the distinct bound counts, asserts that a word32 store
 * through the cell address refuses, asserts that a retained address
 * survives its scheduler plus GC pressure, and asserts that other
 * data labels, function-what misuse, and static positions still
 * refuse.
 */
public final class EnabledCapabilitiesCheck {
  private EnabledCapabilitiesCheck() {}
  private static int checks;

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("enabled-capabilities-");
    Info entry = entry(compile(work, document("ECok", "ok")), "ECok");
    execute("1-cap scheduler", entry, 1);
    execute("4-cap scheduler", entry, 4);
    storeRefusal(work);
    addressSurvival();
    refused("other data label still refuses", work, "ECother", "other-label",
        "literal label is not supported");
    refused("function-what misuse still refuses", work, "ECwhat", "function-what",
        "literal label is not supported");
    refusedStatic("static data label still refuses", work);
    System.out.println("EnabledCapabilitiesCheck: " + checks + " checks passed");
  }

  private static Map<String, Object> id(String module, String name) {
    return module == null ? Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0)
        : Map.of("entity", "binding", "unit", "main", "module", module, "ns", "v", "name", name);
  }

  private static Map<String, Object> binder(String name, List<String> reps) {
    return Map.of("id", id(null, name), "reps", reps);
  }

  /** Shapes: {@code ok} reads the real label; the others mutate it. */
  private static Map<String, Object> document(String module, String shape) {
    Map<String, Object> label =
        switch (shape) {
          case "ok" -> Map.of("l", "label", "name", "enabled_capabilities", "what", "data");
          case "other-label" -> Map.of("l", "label", "name", "other_symbol", "what", "data");
          case "function-what" -> Map.of("l", "label", "name", "enabled_capabilities", "what", "function");
          default -> throw new IllegalArgumentException(shape);
        };
    Object body = Map.of("e", "op", "op", Map.of("k", "primop", "name", "readWord32OffAddr#"),
        "args", List.of(Map.of("lit", label),
            Map.of("lit", Map.of("l", "number", "type", "int", "value", "0")),
            Map.of("var", id(null, "s"))),
        "result_reps", List.of("word32"));
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure", "update", "reentrant",
        "ccs", "dont-care", "free", List.of(),
        "args", List.of(binder("u", List.of("lifted")), binder("s", List.of())), "body", body,
        "type_reps", List.of("word32")));
    List<Object> bindings = List.of(Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder", Map.of("id", id(module, "entry"), "reps", List.of("lifted"), "exported", true),
            "rhs", rhs))));
    return envelope(module, bindings);
  }

  /** A static constructor field holding the data label (no fiber in scope). */
  private static Map<String, Object> staticDocument(String module) {
    Map<String, Object> soloTycon =
        Map.of("entity", "tycon", "unit", "ghc-internal", "module", "GHC.Internal.Types", "ns", "t", "name", "Solo#");
    Map<String, Object> soloCon = Map.of("entity", "constructor", "unit", "ghc-internal",
        "module", "GHC.Internal.Types", "ns", "d", "name", "MkSolo#");
    List<Object> bindings = List.of(Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder", Map.of("id", id(module, "lvl"), "reps", List.of("lifted"), "exported", true),
            "rhs", Map.of("kind", "con", "ccs", "dont-care", "con", soloCon,
                "args", List.of(Map.of("lit",
                    Map.of("l", "label", "name", "enabled_capabilities", "what", "data"))))))));
    Map<String, Object> doc = new java.util.LinkedHashMap<>(envelope(module, bindings));
    List<Object> constructors =
        List.of(Map.of("id", soloCon, "rep_arity", 1, "tag", 1, "tycon", soloTycon, "unboxed", "tuple"));
    List<Object> tycons =
        List.of(Map.of("id", soloTycon, "constructors", List.of(Map.of("id", soloCon, "tag", 1))));
    doc.put("constructors", constructors);
    doc.put("tycons", tycons);
    return doc;
  }

  /**
   * A write through the cell address: {@code writeWord32OffAddr#
   * enabled_capabilities 0 999 void#} sequenced under a {@code (##)}
   * case (libdwPoolClear shape), returning {@code 0#} when (never)
   * the store succeeds.
   */
  private static Map<String, Object> writeDocument(String module) {
    Map<String, Object> unitCon = Map.of("entity", "constructor", "unit", "ghc-internal",
        "module", "GHC.Internal.Types", "ns", "d", "name", "(##)");
    Map<String, Object> unitTycon = Map.of("entity", "tycon", "unit", "ghc-internal",
        "module", "GHC.Internal.Types", "ns", "t", "name", "Unit#");
    Map<String, Object> label =
        Map.of("l", "label", "name", "enabled_capabilities", "what", "data");
    Map<String, Object> voidVar = Map.of("entity", "binding", "module", "GHC.Internal.Prim",
        "name", "void#", "ns", "v", "unit", "ghc-internal");
    Object store = Map.of("e", "op", "op", Map.of("k", "primop", "name", "writeWord32OffAddr#"),
        "args", List.of(Map.of("lit", label),
            Map.of("lit", Map.of("l", "number", "type", "int", "value", "0")),
            Map.of("var", id(null, "val")),
            Map.of("var", voidVar)),
        "result_reps", List.of());
    Object body = Map.of("e", "case", "scrut", store,
        "alt_type", Map.of("t", "multi", "arity", 0),
        "binder", binder("wild", List.of()),
        "alts", List.of(Map.of("con", Map.of("c", "data", "con", unitCon), "binders", List.of(),
            "rhs", Map.of("e", "lit", "lit", Map.of("l", "number", "type", "int", "value", "0")))));
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure", "update", "reentrant",
        "ccs", "dont-care", "free", List.of(),
        "args", List.of(binder("u", List.of("lifted")), binder("val", List.of("word32"))), "body", body,
        "type_reps", List.of("int")));
    List<Object> bindings = List.of(Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder", Map.of("id", id(module, "entry"), "reps", List.of("lifted"), "exported", true),
            "rhs", rhs))));
    Map<String, Object> doc = new java.util.LinkedHashMap<>(envelope(module, bindings));
    doc.put("constructors",
        List.of(Map.of("id", unitCon, "rep_arity", 0, "tag", 1, "tycon", unitTycon, "unboxed", "tuple")));
    doc.put("tycons",
        List.of(Map.of("id", unitTycon, "constructors", List.of(Map.of("id", unitCon, "tag", 1)))));
    doc.put("externals",
        List.of(Map.of("arity", 0, "details", "other", "id", voidVar, "lf", "absent", "reps", List.of())));
    return doc;
  }

  private static Map<String, Object> envelope(String module, List<Object> bindings) {
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "hand-shaped-fixture", "frontend", "enabled-capabilities-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "cccccccccccccccccccccccccccccccc", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of("ffi")), Map.entry("bindings", bindings),
        Map.entry("constructors", List.of()), Map.entry("tycons", List.of()),
        Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, Map<String, Object> doc) throws Exception {
    Path path = work.resolve(((String) Json.obj(doc.get("module"), "module").get("name")) + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static Info entry(Map<String, byte[]> files, String module) throws Exception {
    return new Linker(files).link(module, "entry", 2, List.of("lifted"), List.of("word32"));
  }

  private static void execute(String name, Info entry, int ncaps) {
    Scheduler s = new Scheduler(ncaps);
    Fiber f = new Fiber(1000, 32, true);
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = new Object();
    f.scheduler = s;
    f.next = entry;
    int status = Dispatcher.run(f);
    check(name + " reads bound count status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.w[0] == (long) ncaps);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void storeRefusal(Path work) throws Exception {
    Info write = new Linker(compile(work, writeDocument("ECwrite")))
        .link("ECwrite", "entry", 2, List.of("lifted", "word32"), List.of("int"));
    Scheduler s = new Scheduler(2);
    Fiber f = new Fiber(1000, 32, true);
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = new Object();
    f.w[0] = 999L;
    f.scheduler = s;
    f.next = write;
    String refusal;
    try {
      int status = Dispatcher.run(f);
      refusal = "returned status=" + status + " fault=" + f.faultMessage();
    } catch (IllegalStateException e) {
      refusal = e.getMessage();
    }
    check("word32 store through cell refuses (" + refusal + ")",
        String.valueOf(refusal).contains("read-only"));
  }

  private static void addressSurvival() {
    Scheduler s = new Scheduler(3);
    Fiber f = new Fiber(1000, 32, true);
    f.scheduler = s;
    Addr cell = Scheduler.enabledCapabilitiesOf(f);
    s = null;
    f = null;
    for (int i = 0; i < 200; i++) {
      byte[] junk = new byte[4096];
      if (junk.length == 0) {
        throw new AssertionError("unreachable");
      }
    }
    System.gc();
    check("retained cell address survives scheduler drop + GC", cell.readWideCharOff(0) == 3L);
  }

  private static void refused(
      String name, Path work, String module, String shape, String needle) throws Exception {
    Map<String, byte[]> files;
    try {
      files = compile(work, document(module, shape));
    } catch (Admission.Inconsistent | Codegen.Failure | Json.Refused e) {
      check(name + " (" + e.getClass().getSimpleName() + ": " + e.getMessage() + ")",
          String.valueOf(e.getMessage()).contains(needle));
      return;
    }
    boolean found = false;
    StringBuilder text = new StringBuilder();
    for (var file : files.entrySet()) {
      if (!file.getKey().endsWith(".link.json")) {
        continue;
      }
      text.append(new String(file.getValue(), StandardCharsets.UTF_8));
      Map<String, Object> manifest = Json.obj(Json.parse(file.getValue()), "manifest");
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        if (Json.obj(item.get("id"), "id").get("name").equals("entry")) {
          found |= item.get("kind").equals("refused");
        }
      }
    }
    check(name + " remains refused with pinned message", found && text.toString().contains(needle));
  }

  private static void refusedStatic(String name, Path work) throws Exception {
    Map<String, byte[]> files;
    try {
      files = compile(work, staticDocument("ECstatic"));
    } catch (Admission.Inconsistent | Codegen.Failure | Json.Refused e) {
      check(name + " (" + e.getClass().getSimpleName() + ": " + e.getMessage() + ")",
          String.valueOf(e.getMessage()).contains("scheduler-bound fiber"));
      return;
    }
    boolean found = false;
    StringBuilder text = new StringBuilder();
    for (var file : files.entrySet()) {
      if (!file.getKey().endsWith(".link.json")) {
        continue;
      }
      text.append(new String(file.getValue(), StandardCharsets.UTF_8));
      Map<String, Object> manifest = Json.obj(Json.parse(file.getValue()), "manifest");
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        if (Json.obj(item.get("id"), "id").get("name").equals("lvl")) {
          found |= item.get("kind").equals("refused");
        }
      }
    }
    check(name + " remains refused with pinned message",
        found && text.toString().contains("scheduler-bound fiber"));
  }

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("PASS " + name);
  }
}
