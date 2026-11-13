// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.StableTable;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Static nullPtr regression: a canonical null-addr constructor field must
 * emit the singleton {"null_addr":true} manifest argument and materialize
 * through the production Linker as Addr.nullAddr(), one reference lane.
 * Expression literals were already supported and remain an adjacent control.
 *
 * <p>Run from the repository root with a bounded JDK 25 invocation:
 * {@code timeout 120 java -Xmx768m -XX:ActiveProcessorCount=4 -Xverify:all
 * -cp <rts:compiler:test> ghcjvm.compiler.NullAddrLiteralCheck}.
 */
public final class NullAddrLiteralCheck {
  private NullAddrLiteralCheck() {}

  private static final Path FIXTURES =
      Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/nulladdr");
  private static int checks;

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
    System.out.println("PASS nulladdr: " + name);
  }

  /** Emit a real jar, read its entries back, and remove only owned scratch. */
  private static Map<String, byte[]> compile(String name) throws Exception {
    Path scratch = Files.createTempDirectory("nulladdr-regression-");
    try {
      Map<String, byte[]> emitted = Main.compile(List.of(FIXTURES.resolve(name + ".jstg.json")));
      Path jar = scratch.resolve("program.jar");
      Main.writeJar(jar, emitted);
      Map<String, byte[]> entries = new LinkedHashMap<>();
      try (JarFile archive = new JarFile(jar.toFile())) {
        for (var entry : archive.stream().filter(e -> !e.isDirectory()).toList()) {
          try (var input = archive.getInputStream(entry)) {
            entries.put(entry.getName(), input.readAllBytes());
          }
        }
      }
      return entries;
    } finally {
      try (var paths = Files.walk(scratch)) {
        for (Path path : paths.sorted(Comparator.reverseOrder()).toList()) {
          Files.delete(path);
        }
      }
    }
  }

  private static Map<String, Object> manifest(Map<String, byte[]> entries, String module)
      throws Json.Refused {
    byte[] bytes = entries.get("hs/main/" + module + ".link.json");
    check(module + " manifest emitted", bytes != null, entries.keySet());
    return Json.obj(Json.parse(bytes), "manifest");
  }

  private static Map<String, Object> named(Object rows, String name) throws Json.Refused {
    for (Object row : Json.arr(rows, "rows")) {
      Map<String, Object> item = Json.obj(row, "row");
      if (name.equals(Json.obj(item.get("id"), "id").get("name"))) {
        return item;
      }
    }
    throw new AssertionError("missing manifest row " + name);
  }

  private static boolean pureZero(Object value) {
    return value instanceof Addr addr
        && addr.profile() == Addr.Profile.PURE && addr.token == 0L && addr.owner == null;
  }

  private static Fiber run(Info entry, Object reference, int words, int refs) {
    Fiber fiber = new Fiber(10_000, 4096, true);
    fiber.pushInfo(Stop.frame(words, refs));
    fiber.r[0] = reference;
    fiber.next = entry;
    int status = Dispatcher.run(fiber);
    check(entry.name + " executes", status == Abi.DONE && fiber.faultMessage() == null
        && fiber.raised == null, "status=" + status + " fault=" + fiber.faultMessage());
    check(entry.name + " returns through explicit stack",
        fiber.stackDepthWords() == 0 && fiber.stackDepthRefs() == 0, "unconsumed frame");
    return fiber;
  }

  private static Info link(Map<String, byte[]> entries, String module, String name,
      String argument, String result) throws Exception {
    return new Linker(entries).link(module, name, 1, List.of(argument), List.of(result));
  }

  private static boolean invokes(byte[] bytes, String name, String descriptor) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(element -> element instanceof InvokeInstruction)
        .map(element -> (InvokeInstruction) element)
        .anyMatch(call -> call.opcode() == Opcode.INVOKESTATIC
            && call.method().owner().asInternalName().equals("ghcjvm/rts/Addr")
            && call.method().name().stringValue().equals(name)
            && call.typeSymbol().descriptorString().equals(descriptor));
  }

  private static Object expressionControl() throws Exception {
    Map<String, byte[]> entries = compile("NullAddrExpr");
    Map<String, Object> doc = manifest(entries, "NullAddrExpr");
    check("expression null admits", "function".equals(named(doc.get("bindings"), "entry").get("kind")), doc);
    byte[] code = entries.get("hs/main/NullAddrExpr.class");
    check("expression invokes exact Addr.nullAddr factory",
        invokes(code, "nullAddr", "()Lghcjvm/rts/Addr;"), "missing factory invocation");
    check("eqAddr invokes carrier equality",
        invokes(code, "eqCarrier", "(Ljava/lang/Object;Ljava/lang/Object;)Z"), "wrong equality ABI");
    Object value = run(link(entries, "NullAddrExpr", "entry", "int", "addr"), null, 0, 1).r[0];
    check("expression result is an actual PURE zero Addr carrier", pureZero(value), value);
    check("expression equals public null factory", Addr.eqCarrier(value, Addr.nullAddr()), value);
    check("generated eqAddr matches null", eqNull(entries, value) == 1L, "expected 1");
    check("generated eqAddr rejects nonzero PURE", eqNull(entries, Addr.pure(7)) == 0L, "expected 0");
    StableTable.StablePtr stable = StableTable.RUNTIME.mkPtr(new Object());
    try {
      check("generated eqAddr rejects mixed StablePtr carrier", eqNull(entries, stable) == 0L, "expected 0");
    } finally {
      StableTable.RUNTIME.free(stable.id);
    }
    return value;
  }

  private static long eqNull(Map<String, byte[]> entries, Object value) throws Exception {
    return run(link(entries, "NullAddrExpr", "eqNull", "addr", "int"), value, 1, 0).w[0];
  }

  private static Map<String, byte[]> staticConstructor(Object expressionNull) throws Exception {
    Map<String, byte[]> entries = compile("NullAddrStatic");
    Map<String, Object> doc = manifest(entries, "NullAddrStatic");
    Map<String, Object> binding = named(doc.get("bindings"), "value");
    check("static Ptr-shaped null admits", "static".equals(binding.get("kind")), binding);
    Map<String, Object> definition = named(doc.get("static_defs"), "value");
    List<Object> args = Json.arr(definition.get("args"), "args");
    check("static null emits one strict singleton boolean marker",
        args.equals(List.of(Map.of("null_addr", true))), args);
    Object result = run(link(entries, "NullAddrStatic", "entry", "int", "lifted"), null, 0, 1).r[0];
    check("static constructor has one reference and no word fields", result instanceof Con.R1, result);
    Con.R1 ptr = (Con.R1) result;
    check("static field retains exact addr representation",
        ptr.info.fieldCount() == 1 && "addr".equals(ptr.info.fieldSemanticRep(0)), ptr.info);
    check("static field is PURE zero, not Java null or an integer", pureZero(ptr.r0), ptr.r0);
    check("static and expression null compare equal", Addr.eqCarrier(ptr.r0, expressionNull), ptr.r0);
    check("linker marks the resulting constructor static", ptr.isGuestStatic(), ptr);
    return entries;
  }

  private static void mixedFields(Object expressionNull) throws Exception {
    Map<String, byte[]> entries = compile("NullAddrMixed");
    Map<String, Object> doc = manifest(entries, "NullAddrMixed");
    check("mixed static admits", "static".equals(named(doc.get("bindings"), "value").get("kind")), doc);
    Object result = run(link(entries, "NullAddrMixed", "entry", "int", "lifted"), null, 0, 1).r[0];
    check("mixed constructor uses separate word/reference lanes", result instanceof Con.W2R2, result);
    Con.W2R2 mixed = (Con.W2R2) result;
    check("mixed words keep declaration order", mixed.word(0) == 11L && mixed.word(1) == 22L, "wrong word lanes");
    check("mixed null fields occupy reference lanes", pureZero(mixed.ref(0)) && pureZero(mixed.ref(1)), "wrong ref lanes");
    check("mixed null fields equal expression carrier",
        Addr.eqCarrier(mixed.ref(0), expressionNull) && Addr.eqCarrier(mixed.ref(1), expressionNull), "wrong value");
  }

  private static Map<String, byte[]> replaceManifest(Map<String, byte[]> entries, String module,
      Map<String, Object> doc) {
    Map<String, byte[]> changed = new LinkedHashMap<>(entries);
    changed.put("hs/main/" + module + ".link.json", Json.render(doc).getBytes(StandardCharsets.UTF_8));
    return changed;
  }

  private static void refused(String name, Map<String, byte[]> entries, String module,
      String needle) throws Exception {
    try {
      link(entries, module, "entry", "int", "lifted");
    } catch (Linker.Refused | Json.Refused expected) {
      check(name + " typed refusal", expected.getMessage().contains(needle), expected.getMessage());
      return;
    }
    throw new AssertionError(name + " was accepted");
  }

  private static void markerRefusals(Map<String, byte[]> entries) throws Exception {
    for (String rep : List.of("lifted", "unlifted", "boxed", "int", "word", "void")) {
      Map<String, Object> doc = manifest(entries, "NullAddrStatic");
      // Json.obj views are unmodifiable: copy the constructors chain.
      List<Object> cons = new ArrayList<>(Json.arr(doc.get("constructors"), "constructors"));
      Map<String, Object> con = new LinkedHashMap<>(Json.obj(cons.getFirst(), "constructor"));
      con.put("field_reps", List.of(rep));
      cons.set(0, con);
      Map<String, Object> changed = new LinkedHashMap<>(doc);
      changed.put("constructors", cons);
      refused("null marker in " + rep + " field", replaceManifest(entries, "NullAddrStatic", changed),
          "NullAddrStatic", rep.equals("void") ? "representation void" : "puts a null address in a non-addr field");
    }
    List<Map<String, Object>> malformed = List.of(
        Map.of("null_addr", false),
        Map.of("null_addr", "true"),
        Map.of("null_addr", 1),
        Map.of("null_addr", true, "extra", true),
        Map.of("null_addr", true, "word", "0"),
        Map.of("null_addr", true, "label", "libdwPoolRelease"),
        Map.of("null_addr", true, "static", Map.of("entity", "binding", "unit", "main",
            "module", "NullAddrStatic", "ns", "v", "name", "value"), "kind", "binding"));
    for (Map<String, Object> arg : malformed) {
      Map<String, Object> doc = manifest(entries, "NullAddrStatic");
      // Json.obj views are unmodifiable: copy the static_defs chain.
      List<Object> defs = new ArrayList<>(Json.arr(doc.get("static_defs"), "static_defs"));
      int at = -1;
      for (int i = 0; i < defs.size(); i++) {
        Map<String, Object> row = Json.obj(defs.get(i), "row");
        if ("value".equals(Json.obj(row.get("id"), "id").get("name"))) {
          at = i;
        }
      }
      if (at < 0) {
        throw new AssertionError("missing manifest row value");
      }
      Map<String, Object> row = new LinkedHashMap<>(Json.obj(defs.get(at), "row"));
      row.put("args", List.of(arg));
      defs.set(at, row);
      Map<String, Object> changed = new LinkedHashMap<>(doc);
      changed.put("static_defs", defs);
      refused("malformed marker " + Json.render(arg), replaceManifest(entries, "NullAddrStatic", changed),
          "NullAddrStatic", "has a malformed null-addr marker");
    }
  }

  private static void adjacentRefusals() throws Exception {
    Map<String, byte[]> words = compile("NullAddrWordInAddr");
    refused("numeric zero remains a word, never null Addr", words, "NullAddrWordInAddr",
        "puts a word in a reference field");
    Map<String, byte[]> label = compile("NullAddrDataLabel");
    Map<String, Object> doc = manifest(label, "NullAddrDataLabel");
    String needle = "literal data label in static position needs a scheduler-bound fiber";
    check("static scheduler data label admission refusal retained",
        needle.equals(named(doc.get("bindings"), "value").get("refusal")), doc);
    refused("static scheduler data label link refusal retained", label, "NullAddrDataLabel", needle);
  }

  private static void readerRefusals() throws Exception {
    try {
      Reader.read(Files.readAllBytes(FIXTURES.resolve("NullAddrExtraValue.jstg.json")));
      throw new AssertionError("null-addr with extra value was accepted by Reader");
    } catch (Json.Refused expected) {
      check("full document rejects null-addr extra value", expected.getMessage().equals("null-addr literal must be exactly {l:null-addr}"), expected.getMessage());
    }
    for (Map.Entry<String, Object> extra : Map.<String, Object>of(
        "type", "word", "reps", List.of("addr"), "bytes", "00").entrySet()) {
      Map<String, Object> literal = new LinkedHashMap<>(Map.of("l", "null-addr"));
      literal.put(extra.getKey(), extra.getValue());
      try {
        Reader.lit(literal);
        throw new AssertionError("null-addr extra " + extra.getKey() + " was accepted by Reader");
      } catch (Json.Refused expected) {
        check("literal rejects null-addr extra " + extra.getKey(), expected.getMessage().equals("null-addr literal must be exactly {l:null-addr}"), expected.getMessage());
      }
    }
  }

  public static void main(String[] args) throws Exception {
    Object expressionNull = expressionControl();
    Map<String, byte[]> entries = staticConstructor(expressionNull);
    mixedFields(expressionNull);
    markerRefusals(entries);
    adjacentRefusals();
    readerRefusals();
    System.out.println("NullAddrLiteralCheck: " + checks + " checks passed");
  }
}
