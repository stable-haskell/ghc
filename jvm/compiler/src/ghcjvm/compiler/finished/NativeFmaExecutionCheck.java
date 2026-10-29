// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Executes source-produced scalar FMA finished methods against the frozen native oracle.
 * Default mode checks the two-worker library envelope e04819de868c162a97772892326b88ea
 * 5b341f5833d952337b02b2577332523f. {@code --all8} checks the eight-worker envelope
 * 59622c803104512e2095412a177c9dde1db13d2c1709d5a2045a7ee8d262f83c, produced from
 * frontend document 830662d7b11169d2a5dd2eddc4111cf2a87c2f4113630a734715e2f526d9a402
 * and source 0eb421151ba2bd2720e29c5c49707de5be991c363e8c57ad67f4f19d1ad7eddc.
 */
public final class NativeFmaExecutionCheck {
  private NativeFmaExecutionCheck() {}

  private static final String ALL_EIGHT_ENVELOPE_SHA =
      "59622c803104512e2095412a177c9dde1db13d2c1709d5a2045a7ee8d262f83c";
  private static final String ALL_EIGHT_DOC_SHA =
      "830662d7b11169d2a5dd2eddc4111cf2a87c2f4113630a734715e2f526d9a402";
  private static final String ALL_EIGHT_SOURCE_SHA =
      "0eb421151ba2bd2720e29c5c49707de5be991c363e8c57ad67f4f19d1ad7eddc";
  private static final String ALL_EIGHT_FIXTURE_SHA =
      "0eb421151ba2bd2720e29c5c49707de5be991c363e8c57ad67f4f19d1ad7eddc";

  private record Inputs(long x, long y, long z) {}

  private static final int[] EDGE_ROWS = {0, 1, 5, 9, 14, 17, 20, 23};
  private static final int[] ALL_ROWS = java.util.stream.IntStream.range(0, 24).toArray();
  private static final Inputs[] FLOAT_INPUTS = {
      new Inputs(0x3f800001L, 0x3f7ffffeL, 0xbf800000L),
      new Inputs(0x3f800001L, 0x3f7ffffeL, 0x3f800000L),
      new Inputs(0x00000000L, 0x3f800000L, 0x80000000L),
      new Inputs(0x00000001L, 0x3f000000L, 0x00000001L),
      new Inputs(0x7f7fffffL, 0x40000000L, 0xff7fffffL),
      new Inputs(0x7f800000L, 0x00000000L, 0x3f800000L),
      new Inputs(0x7fc12345L, 0x40000000L, 0x3f800000L),
      new Inputs(0xbfc00000L, 0x40100000L, 0x3f400000L)
  };
  private static final Inputs[] DOUBLE_INPUTS = {
      new Inputs(0x3ff0000000000001L, 0x3feffffffffffffeL, 0xbff0000000000000L),
      new Inputs(0x3ff0000000000001L, 0x3feffffffffffffeL, 0x3ff0000000000000L),
      new Inputs(0x0000000000000000L, 0x3ff0000000000000L, 0x8000000000000000L),
      new Inputs(0x0000000000000001L, 0x3fe0000000000000L, 0x0000000000000001L),
      new Inputs(0x7fefffffffffffffL, 0x4000000000000000L, 0xffefffffffffffffL),
      new Inputs(0x7ff0000000000000L, 0x0000000000000000L, 0x3ff0000000000000L),
      new Inputs(0x7ff8123456789abcL, 0x4000000000000000L, 0x3ff0000000000000L),
      new Inputs(0xbff8000000000000L, 0x4002000000000000L, 0x3fe8000000000000L)
  };
  private static final Inputs[] ALL_FLOAT_INPUTS = {
      new Inputs(0x3f800001L, 0x3f7ffffeL, 0xbf800000L),
      new Inputs(0x3f800001L, 0x3f7ffffeL, 0x3f800000L),
      new Inputs(0x3f800001L, 0x3f800001L, 0xbf800002L),
      new Inputs(0x3f800000L, 0x3f800000L, 0x33800000L),
      new Inputs(0x3f800001L, 0x3f800000L, 0x33800000L),
      new Inputs(0x00000000L, 0x3f800000L, 0x80000000L),
      new Inputs(0x80000000L, 0x3f800000L, 0x00000000L),
      new Inputs(0x80000000L, 0xbf800000L, 0x80000000L),
      new Inputs(0x00000000L, 0xbf800000L, 0x80000000L),
      new Inputs(0x00000001L, 0x3f000000L, 0x00000001L),
      new Inputs(0x00000001L, 0x3f000000L, 0x00000000L),
      new Inputs(0x007fffffL, 0x3f800000L, 0x00000001L),
      new Inputs(0x00800000L, 0x3f000000L, 0x807fffffL),
      new Inputs(0x00800000L, 0x00800000L, 0x80000000L),
      new Inputs(0x7f7fffffL, 0x40000000L, 0xff7fffffL),
      new Inputs(0x7f7fffffL, 0x40000000L, 0x7f7fffffL),
      new Inputs(0x7f7fffffL, 0x3f800000L, 0xff7fffffL),
      new Inputs(0x7f800000L, 0x00000000L, 0x3f800000L),
      new Inputs(0x7f800000L, 0x3f800000L, 0xff800000L),
      new Inputs(0xff800000L, 0xbf800000L, 0xff800000L),
      new Inputs(0x7fc12345L, 0x40000000L, 0x3f800000L),
      new Inputs(0x3f800000L, 0x7f800001L, 0xbf800000L),
      new Inputs(0x3f800000L, 0x40000000L, 0xffc54321L),
      new Inputs(0xbfc00000L, 0x40100000L, 0x3f400000L)
  };
  private static final Inputs[] ALL_DOUBLE_INPUTS = {
      new Inputs(0x3ff0000000000001L, 0x3feffffffffffffeL, 0xbff0000000000000L),
      new Inputs(0x3ff0000000000001L, 0x3feffffffffffffeL, 0x3ff0000000000000L),
      new Inputs(0x3ff0000000000001L, 0x3ff0000000000001L, 0xbff0000000000002L),
      new Inputs(0x3ff0000000000000L, 0x3ff0000000000000L, 0x3ca0000000000000L),
      new Inputs(0x3ff0000000000001L, 0x3ff0000000000000L, 0x3ca0000000000000L),
      new Inputs(0x0000000000000000L, 0x3ff0000000000000L, 0x8000000000000000L),
      new Inputs(0x8000000000000000L, 0x3ff0000000000000L, 0x0000000000000000L),
      new Inputs(0x8000000000000000L, 0xbff0000000000000L, 0x8000000000000000L),
      new Inputs(0x0000000000000000L, 0xbff0000000000000L, 0x8000000000000000L),
      new Inputs(0x0000000000000001L, 0x3fe0000000000000L, 0x0000000000000001L),
      new Inputs(0x0000000000000001L, 0x3fe0000000000000L, 0x0000000000000000L),
      new Inputs(0x000fffffffffffffL, 0x3ff0000000000000L, 0x0000000000000001L),
      new Inputs(0x0010000000000000L, 0x3fe0000000000000L, 0x800fffffffffffffL),
      new Inputs(0x0010000000000000L, 0x0010000000000000L, 0x8000000000000000L),
      new Inputs(0x7fefffffffffffffL, 0x4000000000000000L, 0xffefffffffffffffL),
      new Inputs(0x7fefffffffffffffL, 0x4000000000000000L, 0x7fefffffffffffffL),
      new Inputs(0x7fefffffffffffffL, 0x3ff0000000000000L, 0xffefffffffffffffL),
      new Inputs(0x7ff0000000000000L, 0x0000000000000000L, 0x3ff0000000000000L),
      new Inputs(0x7ff0000000000000L, 0x3ff0000000000000L, 0xfff0000000000000L),
      new Inputs(0xfff0000000000000L, 0xbff0000000000000L, 0xfff0000000000000L),
      new Inputs(0x7ff8123456789abcL, 0x4000000000000000L, 0x3ff0000000000000L),
      new Inputs(0x3ff0000000000000L, 0x7ff0000000000001L, 0xbff0000000000000L),
      new Inputs(0x3ff0000000000000L, 0x4000000000000000L, 0xfff8fedcba987654L),
      new Inputs(0xbff8000000000000L, 0x4002000000000000L, 0x3fe8000000000000L)
  };

  private static int checks;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) throw new AssertionError("FAIL " + name);
  }

  private static Map<Integer, Long> readOracle(Path path) throws Exception {
    byte[] bytes = Files.readAllBytes(path);
    String sha = hex(MessageDigest.getInstance("SHA-256").digest(bytes));
    check("native FMA expectation SHA is the preserved oracle",
        sha.equals("4756a38eb9164cced1203610dc6d55298dc3cdc87bf88947eb9f1f614666ca1d"));
    List<String> lines = Files.readAllLines(path, StandardCharsets.US_ASCII);
    Map<Integer, Long> result = new HashMap<>();
    for (String line : lines) {
      String[] cols = line.split(" ");
      if (cols.length != 2) throw new AssertionError("bad native FMA oracle row: " + line);
      if (result.put(Integer.parseInt(cols[0]), Long.parseLong(cols[1])) != null) {
        throw new AssertionError("duplicate native FMA oracle selector: " + cols[0]);
      }
    }
    check("native FMA expectation has all 385 ordered observations", result.size() == 385
        && result.keySet().stream().mapToInt(Integer::intValue).min().orElse(-1) == 0
        && result.keySet().stream().mapToInt(Integer::intValue).max().orElse(-1) == 384);
    check("native FMA default selector remains -1", Long.valueOf(-1).equals(result.get(384)));
    return Map.copyOf(result);
  }

  private static String hex(byte[] bytes) {
    StringBuilder out = new StringBuilder(bytes.length * 2);
    for (byte value : bytes) out.append(String.format("%02x", value & 0xff));
    return out.toString();
  }

  private static void renderEnvelopeValue(StringBuilder out, Object value) {
    if (value instanceof String text) {
      out.append('"');
      for (int i = 0; i < text.length(); i++) {
        char c = text.charAt(i);
        if (c == '"' || c == '\\') out.append('\\').append(c);
        else if (c < 0x20) {
          out.append("\\u00").append(Character.forDigit(c >> 4, 16))
              .append(Character.forDigit(c & 0xf, 16));
        } else out.append(c);
      }
      out.append('"');
    } else if (value instanceof Integer || value instanceof Long) {
      out.append(value);
    } else if (value instanceof Boolean flag) {
      out.append(flag ? "true" : "false");
    } else if (value instanceof List<?> items) {
      out.append('[');
      for (int i = 0; i < items.size(); i++) {
        if (i != 0) out.append(',');
        renderEnvelopeValue(out, items.get(i));
      }
      out.append(']');
    } else if (value instanceof Map<?, ?> fields) {
      List<String> keys = fields.keySet().stream().map(String.class::cast).sorted().toList();
      out.append('{');
      for (int i = 0; i < keys.size(); i++) {
        if (i != 0) out.append(',');
        renderEnvelopeValue(out, keys.get(i));
        out.append(':');
        renderEnvelopeValue(out, fields.get(keys.get(i)));
      }
      out.append('}');
    } else {
      throw new AssertionError("unsupported envelope method JSON value: " + value);
    }
  }

  private static String renderEnvelopeValue(Object value) {
    StringBuilder out = new StringBuilder();
    renderEnvelopeValue(out, value);
    return out.toString();
  }

  private static FinishedModuleReplay.FinishedMethod readMethod(String methodJson,
      String label, String expectedSha) throws Exception {
    byte[] bytes = methodJson.getBytes(StandardCharsets.UTF_8);
    String sha = hex(MessageDigest.getInstance("SHA-256").digest(bytes));
    if (expectedSha != null) {
      check("source-produced FMA method bytes match captured " + label,
          sha.equals(expectedSha));
    }
    FinishedModuleReplay.FinishedMethod method =
        FinishedModuleReplay.decode(methodJson);
    if (method.infos().size() != 1) {
      throw new AssertionError("FMA method must carry exactly one info: " + label);
    }
    var info = method.infos().get(0);
    if (info.kind() != FinishedModuleReplay.InfoKind.FUNCTION
        || info.incomingW() != 3 || info.incomingR() != 0
        || info.savedW() != 0 || info.savedR() != 0) {
      throw new AssertionError("FMA worker geometry is not W3 -> W0: " + info);
    }
    return method;
  }

  private static byte[] emit(FinishedModuleReplay.FinishedMethod method) {
    int label = method.infos().get(0).index();
    ModuleCodeWriter.ModuleSpec spec = new ModuleCodeWriter.ModuleSpec(
        method.owner().replace('/', '.'), List.of(method), List.of(method.binding()),
        List.of(), List.of(), List.of(), label);
    return ModuleCodeWriter.buildCollection(spec);
  }

  private static Class<?> define(String binaryName, byte[] bytes) {
    class GeneratedLoader extends ClassLoader {
      GeneratedLoader() { super(NativeFmaExecutionCheck.class.getClassLoader()); }
      Class<?> define() { return defineClass(binaryName, bytes, 0, bytes.length); }
    }
    return new GeneratedLoader().define();
  }

  private static Object load(String binaryName, byte[] bytes,
      FinishedModuleReplay.FinishedMethod method) throws Exception {
    return load(binaryName, bytes, method, new Info[0], new Object[0], new Info[0]);
  }

  private static Object load(String binaryName, byte[] bytes,
      FinishedModuleReplay.FinishedMethod method, Info[] imports, Object[] statics,
      Info[] constructors) throws Exception {
    ClassModel model = ClassFile.of().parse(bytes);
    var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
            model.superclass().orElseThrow().asSymbol()))
            .orElse(ClassHierarchyResolver.defaultResolver())));
    var errors = verifier.verify(model);
    check("FMA finished class passes JVM class verification", errors.isEmpty());
    Class<?> generated = define(binaryName, bytes);
    Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(imports, statics, constructors);
    check("FMA finished class loads and constructs", instance != null);
    check("FMA Info keeps the source RETURN ABI label",
        ((Info) generated.getMethod("info", int.class).invoke(
            instance, method.infos().get(0).index())).kind == Abi.FUNCTION);
    return instance;
  }

  private static void runRows(String width,
      FinishedModuleReplay.FinishedMethod method, Object instance,
      Map<Integer, Long> oracle, Inputs[] inputs, boolean float32) throws Exception {
    var run = instance.getClass().getMethod("run", int.class, Fiber.class);
    for (int i = 0; i < EDGE_ROWS.length; i++) {
      int row = EDGE_ROWS[i];
      Inputs input = inputs[i];
      Fiber fiber = new Fiber(1000L, 128, false);
      fiber.w[0] = float32 ? input.x() & 0xffff_ffffL : input.x();
      fiber.w[1] = float32 ? input.y() & 0xffff_ffffL : input.y();
      fiber.w[2] = float32 ? input.z() & 0xffff_ffffL : input.z();
      long originalY = fiber.w[1];
      long originalZ = fiber.w[2];
      int status = (int) run.invoke(instance, method.infos().get(0).index(), fiber);
      check(width + " row " + row + " returns ABI status 2", status == Abi.RETURN);
      check(width + " row " + row + " preserves input W1/W2", 
          fiber.w[1] == originalY && fiber.w[2] == originalZ);
      int bitsSelector = float32 ? row : 96 + row;
      int flagSelector = float32 ? 192 + row : 288 + row;
      boolean expectedNaN = oracle.get(flagSelector) == 1L;
      boolean actualNaN;
      long actualBits;
      if (float32) {
        int raw = (int) fiber.w[0];
        float value = Float.intBitsToFloat(raw);
        actualNaN = value != value;
        actualBits = Integer.toUnsignedLong(raw);
      } else {
        double value = Double.longBitsToDouble(fiber.w[0]);
        actualNaN = value != value;
        actualBits = fiber.w[0];
      }
      check(width + " row " + row + " follows native NaN classification",
          actualNaN == expectedNaN);
      if (!expectedNaN) {
        check(width + " row " + row + " preserves exact native result bits",
            actualBits == oracle.get(bitsSelector));
      }
    }
  }

  private record Library(Map<String, byte[]> entries,
      List<FinishedModuleReplay.FinishedMethod> methods) {}

  private static Library buildLibraryEnvelope(Path path) throws Exception {
    byte[] envelope = Files.readAllBytes(path);
    String sha = hex(MessageDigest.getInstance("SHA-256").digest(envelope));
    check("actual source-produced FMA library envelope hash is pinned",
        sha.equals("e04819de868c162a97772892326b88ea5b341f5833d952337b02b2577332523f"));
    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(envelope);
    check("library envelope builds exactly its class and link manifest",
        entries.size() == 2 && entries.keySet().stream().anyMatch(n -> n.endsWith(".class"))
            && entries.keySet().stream().anyMatch(n -> n.endsWith(".link.json")));
    Map<String, Object> decoded = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.parse(new String(envelope, StandardCharsets.UTF_8)),
        "envelope");
    List<Object> methodRows = ModuleEnvelopeMain.EnvelopeJson.arr(
        decoded.get("methods"), "envelope.methods");
    check("library envelope carries both source-produced FMA workers", methodRows.size() == 2);
    if (methodRows.size() != 2) throw new AssertionError("FMA worker envelope method count");
    List<FinishedModuleReplay.FinishedMethod> methods = List.of(
        readMethod(renderEnvelopeValue(methodRows.get(0)), "fmaFloat",
            "c88ffe707781cd5ee41de0458c35513f1f7bca1fa7636871335329b88a795068"),
        readMethod(renderEnvelopeValue(methodRows.get(1)), "fmaDouble",
            "4484774c6709fdd877d2acb63852a8144d62667f103be1daaeddce32eaea896b"));
    check("library FMA methods retain source binding order",
        methods.get(0).binding().name().equals("fmaFloat")
            && methods.get(1).binding().name().equals("fmaDouble"));
    return new Library(entries, methods);
  }

  private static Object loadLibrary(Map<String, byte[]> entries,
      FinishedModuleReplay.FinishedMethod method) throws Exception {
    String classEntry = entries.keySet().stream().filter(n -> n.endsWith(".class"))
        .findFirst().orElseThrow(() -> new AssertionError("library class entry missing"));
    String linkEntry = entries.keySet().stream().filter(n -> n.endsWith(".link.json"))
        .findFirst().orElseThrow(() -> new AssertionError("library link manifest missing"));
    check("envelope class identity matches source method owner",
        classEntry.equals(method.owner() + ".class"));
    Map<String, Object> manifest = Json.obj(Json.parse(entries.get(linkEntry)), "manifest");
    check("library manifest class matches its emitted class entry",
        (Json.str(manifest.get("class"), "manifest.class") + ".class").equals(classEntry));
    Info[] imports = new Info[Json.arr(manifest.get("imports"), "manifest.imports").size()];
    Object[] statics = new Object[Json.arr(manifest.get("statics"), "manifest.statics").size()];
    Info[] constructors = new Info[
        Json.arr(manifest.get("constructors"), "manifest.constructors").size()];
    return load(method.owner().replace('/', '.'), entries.get(classEntry), method,
        imports, statics, constructors);
  }

  private static Library buildAllEightLibraryEnvelope(Path path, Path fixturePath)
      throws Exception {
    String fixtureSha = hex(MessageDigest.getInstance("SHA-256")
        .digest(Files.readAllBytes(fixturePath)));
    check("eight-worker fixture source hash is pinned", fixtureSha.equals(ALL_EIGHT_FIXTURE_SHA));
    byte[] envelope = Files.readAllBytes(path);
    String sha = hex(MessageDigest.getInstance("SHA-256").digest(envelope));
    Map<String, Object> decoded = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.parse(new String(envelope, StandardCharsets.UTF_8)),
        "envelope");
    String docSha = ModuleEnvelopeMain.EnvelopeJson.str(decoded.get("doc_sha256"),
        "envelope.doc_sha256");
    String sourceSha = ModuleEnvelopeMain.EnvelopeJson.str(decoded.get("source_sha256"),
        "envelope.source_sha256");
    check("actual eight-worker FMA envelope hash is pinned",
        sha.equals(ALL_EIGHT_ENVELOPE_SHA));
    check("eight-worker frontend document hash is pinned", docSha.equals(ALL_EIGHT_DOC_SHA));
    check("eight-worker full source hash is pinned", sourceSha.equals(ALL_EIGHT_SOURCE_SHA));
    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(envelope);
    check("eight-worker library builds one class and its link manifest",
        entries.size() == 2 && entries.keySet().stream().anyMatch(n -> n.endsWith(".class"))
            && entries.keySet().stream().anyMatch(n -> n.endsWith(".link.json")));
    List<Object> rows = ModuleEnvelopeMain.EnvelopeJson.arr(decoded.get("methods"), "methods");
    List<String> names = List.of("fmaFloat", "fmsubFloat", "fnmaddFloat", "fnmsubFloat",
        "fmaDouble", "fmsubDouble", "fnmaddDouble", "fnmsubDouble");
    check("library envelope carries the eight ordered FMA workers", rows.size() == names.size());
    if (rows.size() != names.size()) throw new AssertionError("FMA worker envelope method count");
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    for (int i = 0; i < rows.size(); i++) {
      FinishedModuleReplay.FinishedMethod method =
          readMethod(renderEnvelopeValue(rows.get(i)), names.get(i), null);
      check("envelope worker binding order " + i,
          method.binding().name().equals(names.get(i))
              && method.binding().unit().equals("main")
              && method.binding().module().equals("NativeFma")
              && method.binding().entity().equals("binding")
              && method.binding().ns().equals("v"));
      methods.add(method);
    }
    return new Library(entries, List.copyOf(methods));
  }

  private static void runAllRows(String label,
      FinishedModuleReplay.FinishedMethod method, Object instance,
      Map<Integer, Long> oracle, Inputs[] inputs, boolean float32, int variant)
      throws Exception {
    var run = instance.getClass().getMethod("run", int.class, Fiber.class);
    int width = float32 ? 0 : 1;
    for (int row : ALL_ROWS) {
      Inputs input = inputs[row];
      Fiber fiber = new Fiber(1000L, 128, false);
      fiber.w[0] = float32 ? input.x() & 0xffff_ffffL : input.x();
      fiber.w[1] = float32 ? input.y() & 0xffff_ffffL : input.y();
      fiber.w[2] = float32 ? input.z() & 0xffff_ffffL : input.z();
      long originalY = fiber.w[1];
      long originalZ = fiber.w[2];
      int status = (int) run.invoke(instance, method.infos().get(0).index(), fiber);
      check(label + " row " + row + " returns ABI status 2", status == Abi.RETURN);
      check(label + " row " + row + " preserves input W1/W2",
          fiber.w[1] == originalY && fiber.w[2] == originalZ);
      int selector = 96 * width + 24 * variant + row;
      int nanSelector = 192 + selector;
      boolean expectedNaN = oracle.get(nanSelector) == 1L;
      boolean actualNaN;
      long actualBits;
      if (float32) {
        int raw = (int) fiber.w[0];
        float value = Float.intBitsToFloat(raw);
        actualNaN = value != value;
        actualBits = Integer.toUnsignedLong(raw);
      } else {
        double value = Double.longBitsToDouble(fiber.w[0]);
        actualNaN = value != value;
        actualBits = fiber.w[0];
      }
      check(label + " row " + row + " follows native NaN classification",
          actualNaN == expectedNaN);
      if (!expectedNaN) {
        check(label + " row " + row + " matches exact native bits",
            actualBits == oracle.get(selector));
      }
    }
  }

  private static void fusedDiscriminator() {
    Inputs f = FLOAT_INPUTS[0];
    float fx = Float.intBitsToFloat((int) f.x());
    float fy = Float.intBitsToFloat((int) f.y());
    float fz = Float.intBitsToFloat((int) f.z());
    long floatUnfused = Integer.toUnsignedLong(Float.floatToRawIntBits((fx * fy) + fz));
    check("Float cancellation vector distinguishes fused from separately rounded math",
        floatUnfused == 0L);
    Inputs d = DOUBLE_INPUTS[0];
    double dx = Double.longBitsToDouble(d.x());
    double dy = Double.longBitsToDouble(d.y());
    double dz = Double.longBitsToDouble(d.z());
    check("Double cancellation vector distinguishes fused from separately rounded math",
        Double.doubleToRawLongBits((dx * dy) + dz) == 0L);
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 4 && args[0].equals("--all8")) {
      Map<Integer, Long> oracle = readOracle(Path.of(args[2]));
      Library library = buildAllEightLibraryEnvelope(Path.of(args[1]), Path.of(args[3]));
      Object instance = loadLibrary(library.entries(), library.methods().get(0));
      String[] names = {"fmaFloat", "fmsubFloat", "fnmaddFloat", "fnmsubFloat",
          "fmaDouble", "fmsubDouble", "fnmaddDouble", "fnmsubDouble"};
      fusedDiscriminator();
      for (int i = 0; i < names.length; i++) {
        boolean float32 = i < 4;
        int variant = i % 4;
        FinishedModuleReplay.FinishedMethod method = library.methods().get(i);
        check("all-eight method " + i + " retains expected source identity",
            method.binding().name().equals(names[i]));
        check("all-eight method " + names[i] + " calls the matching Math.fma overload",
            hasFmaCall(method, float32 ? "(FFF)F" : "(DDD)D"));
        runAllRows(names[i], method, instance, oracle,
            float32 ? ALL_FLOAT_INPUTS : ALL_DOUBLE_INPUTS, float32, variant);
      }
      System.out.println("NativeFmaExecutionCheck all8: " + checks + " checks passed");
      return;
    }
    if (args.length != 2) {
      throw new IllegalArgumentException(
          "usage: NativeFmaExecutionCheck LIBRARY_ENVELOPE.json NATIVE_EXPECTED; or "
              + "--all8 LIBRARY_ENVELOPE.json NATIVE_EXPECTED NativeFma.hs");
    }
    Map<Integer, Long> oracle = readOracle(Path.of(args[1]));
    Library library = buildLibraryEnvelope(Path.of(args[0]));
    FinishedModuleReplay.FinishedMethod floatMethod = library.methods().get(0);
    FinishedModuleReplay.FinishedMethod doubleMethod = library.methods().get(1);
    check("Float method owns its three FP operand conversions and Math.fma Float call",
        hasFmaCall(floatMethod, "(FFF)F"));
    check("Double method owns its three FP operand conversions and Math.fma Double call",
        hasFmaCall(doubleMethod, "(DDD)D"));
    fusedDiscriminator();
    runRows("direct Float", floatMethod,
        load(floatMethod.owner().replace('/', '.'), emit(floatMethod), floatMethod),
        oracle, FLOAT_INPUTS, true);
    runRows("direct Double", doubleMethod,
        load(doubleMethod.owner().replace('/', '.'), emit(doubleMethod), doubleMethod),
        oracle, DOUBLE_INPUTS, false);
    Object envelopeModule = loadLibrary(library.entries(), floatMethod);
    runRows("envelope Float", floatMethod, envelopeModule, oracle, FLOAT_INPUTS, true);
    runRows("envelope Double", doubleMethod, envelopeModule, oracle, DOUBLE_INPUTS, false);
    System.out.println("NativeFmaExecutionCheck: " + checks + " checks passed");
  }

  private static boolean hasFmaCall(
      FinishedModuleReplay.FinishedMethod method, String descriptor) {
    return method.code().stream().anyMatch(op -> op instanceof FinishedModuleReplay.InvokeOp call
        && call.op().equals("invokestatic")
        && call.owner().equals("java.lang.Math") && call.name().equals("fma")
        && call.descriptor().equals(descriptor));
  }
}
