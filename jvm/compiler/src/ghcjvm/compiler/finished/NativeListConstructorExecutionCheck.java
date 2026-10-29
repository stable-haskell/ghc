// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HeapClosureOps;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Pap;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** Executes the source-produced cgrun004 local constructor chain before its tail call. */
public final class NativeListConstructorExecutionCheck {
  private NativeListConstructorExecutionCheck() {}

  private static final String ENVELOPE_SHA =
      "5ec1bd20fc5641b2a74520a1c57a58e420a184fc1bf4c1c68a5473b8f67fc1d0";
  private static final String DOC_SHA =
      "5eda5bcc7e8f11095504cd4bedfe6c6a945277ef00de7fd93bf1c08e524c3cce";
  private static final String SOURCE_SHA =
      "1a0213529f9a84fe5e68c128599a97da971b63c1cf7953b6fd4a80797b514aa4";

  private static int checks;

  private static void check(String label, boolean value) {
    checks++;
    if (!value) throw new AssertionError("FAIL " + label);
  }

  private static String hex(byte[] bytes) throws Exception {
    return java.util.HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static Map<String, Object> object(Object value, String where) {
    try {
      return Json.obj(value, where);
    } catch (Json.Refused e) {
      throw new AssertionError(where + ": " + e.getMessage(), e);
    }
  }

  private static List<Object> array(Object value, String where) {
    try {
      return Json.arr(value, where);
    } catch (Json.Refused e) {
      throw new AssertionError(where + ": " + e.getMessage(), e);
    }
  }

  private static String string(Object value, String where) {
    try {
      return Json.str(value, where);
    } catch (Json.Refused e) {
      throw new AssertionError(where + ": " + e.getMessage(), e);
    }
  }

  private static int number(Object value, String where) {
    try {
      return Json.num(value, where);
    } catch (Json.Refused e) {
      throw new AssertionError(where + ": " + e.getMessage(), e);
    }
  }

  private static String bindingKey(Map<String, Object> row) {
    Map<String, Object> id = object(row.get("id"), "row.id");
    return string(id.get("unit"), "id.unit") + "/"
        + string(id.get("module"), "id.module") + "/"
        + string(id.get("name"), "id.name");
  }

  private static byte repCode(String rep) {
    return switch (rep) {
      case "lifted", "unlifted", "boxed", "addr" -> Abi.REP_REF;
      case "int" -> Abi.REP_INT;
      case "word" -> Abi.REP_WORD;
      case "float" -> Abi.REP_FLOAT;
      case "double" -> Abi.REP_DOUBLE;
      default -> throw new AssertionError("unexpected constructor representation " + rep);
    };
  }

  private static Info[] constructorInfos(List<Object> rows) {
    Info[] infos = new Info[rows.size()];
    for (int i = 0; i < rows.size(); i++) {
      Map<String, Object> row = object(rows.get(i), "manifest.constructors[" + i + "]");
      Map<String, Object> id = object(row.get("id"), "constructor.id");
      String name = string(id.get("name"), "constructor.id.name");
      List<Object> fields = array(row.get("field_reps"), "constructor.field_reps");
      byte[] lanes = new byte[fields.size()];
      String[] semantic = new String[fields.size()];
      for (int j = 0; j < fields.size(); j++) {
        semantic[j] = string(fields.get(j), "constructor.field_reps[" + j + "]");
        lanes[j] = repCode(semantic[j]);
      }
      infos[i] = Info.constructor(name, number(row.get("tag"), "constructor.tag"), lanes, semantic);
    }
    return infos;
  }

  private static Object[] statics(List<Object> rows, Info[] constructors) {
    Map<String, Info> conByName = new HashMap<>();
    for (Info info : constructors) conByName.put(info.name, info);
    Object[] values = new Object[rows.size()];
    for (int i = 0; i < rows.size(); i++) {
      Map<String, Object> row = object(rows.get(i), "manifest.statics[" + i + "]");
      String kind = string(row.get("kind"), "static.kind");
      String key = bindingKey(row);
      if (key.equals("ghc-internal/GHC.Internal.Types/[]")) {
        Info info = conByName.get("GHC.Internal.Types.[]");
        if (info == null) info = conByName.get("[]");
        if (info == null) throw new AssertionError("source [] constructor descriptor missing");
        values[i] = new Con.C0(info);
      } else if (key.equals("ghc-internal/GHC.Internal.Data.Foldable/length")) {
        // Applying the source's dictionary leaves one reference argument pending. This fake
        // function is only a tail sink; it is never entered or used as an oracle.
        values[i] = Info.blockWithFormal(null, 0, Abi.FUNCTION, "<list-tail-sink>",
            0, 0, 2, 0, 0);
      } else if (kind.equals("caf")) {
        values[i] = null; // The generated module constructor installs its real CAF thunk.
      } else {
        values[i] = new Object();
      }
    }
    return values;
  }

  private static Class<?> define(String binaryName, byte[] bytes) {
    class GeneratedLoader extends ClassLoader {
      GeneratedLoader() { super(NativeListConstructorExecutionCheck.class.getClassLoader()); }
      Class<?> define() { return defineClass(binaryName, bytes, 0, bytes.length); }
    }
    return new GeneratedLoader().define();
  }

  private static void execute(Path path) throws Exception {
    byte[] bytes = Files.readAllBytes(path);
    check("actual cgrun004 envelope hash is pinned", hex(bytes).equals(ENVELOPE_SHA));
    Map<String, Object> envelope = object(Json.parse(bytes), "envelope");
    check("frontend document is the captured cgrun004 source", DOC_SHA.equals(
        string(envelope.get("doc_sha256"), "envelope.doc_sha256")));
    check("source bytes are the pinned cgrun004 input", SOURCE_SHA.equals(
        string(envelope.get("source_sha256"), "envelope.source_sha256")));
    List<Object> methodRows = array(envelope.get("methods"), "envelope.methods");
    check("source producer emitted three cgrun004 methods", methodRows.size() == 3);
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    for (Object row : methodRows) methods.add(FinishedModuleReplay.decode(Json.render(row)));
    check("source list-let method is first and owns its original THUNK entry",
        methods.get(0).infos().get(0).index() == 0
            && methods.get(0).binding().name().equals("main_sat")
            && methods.get(0).infos().get(0).kind() == FinishedModuleReplay.InfoKind.THUNK);

    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(bytes);
    String classEntry = string(envelope.get("class"), "envelope.class") + ".class";
    byte[] classBytes = entries.get(classEntry);
    check("real envelope consumer emits the source module class", classBytes != null);
    ClassModel model = ClassFile.of().parse(classBytes);
    var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
            model.superclass().orElseThrow().asSymbol()))
            .orElse(ClassHierarchyResolver.defaultResolver())));
    check("source-produced list-let class verifies", verifier.verify(model).isEmpty());

    Map<String, Object> manifest = object(envelope.get("manifest"), "manifest");
    List<Object> constructorRows = array(manifest.get("constructors"), "manifest.constructors");
    Info[] constructors = constructorInfos(constructorRows);
    check("canonical I# and : descriptors retain source tags and payload layouts",
        conByName(constructors, "I#", 1, List.of("int"))
            && conByName(constructors, ":", 2, List.of("lifted", "lifted")));
    List<Object> staticRows = array(manifest.get("statics"), "manifest.statics");
    Object[] staticValues = statics(staticRows, constructors);
    Class<?> generated = define(classEntry.substring(0, classEntry.length() - 6).replace('/', '.'),
        classBytes);
    Object module = generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], staticValues, constructors);
    Fiber fiber = new Fiber(1024L, 128, false);
    long allocatedBefore = fiber.allocCounter.get();
    int status = (int) generated.getMethod("run", int.class, Fiber.class)
        .invoke(module, 0, fiber);
    check("source list method returns through generic apply", status == Abi.RETURN);
    check("local scratch registers are cleared before the tail result", fiber.r[1] == null
        && fiber.r[0] instanceof Pap);
    check("tail callee is left partially applied with the source dictionary",
        ((Pap) fiber.r[0]).arityLeft == 1 && ((Pap) fiber.r[0]).refs.length == 1);
    check("explicit tail frame remains the REF apply frame", fiber.topInfo() == ApplyFrame.ref());
    fiber.popR(); // Apply frame.
    Object value = fiber.popR(); // The exact final list that the source tail applies.
    Info nilInfo = constructorByName(constructors, "[]");
    check("the list tail is the canonical source [] static", value instanceof Con.R2);
    Con cell = (Con) value;
    long allocationBytes = 0;
    for (int n = 9; n >= 1; n--) {
      check("list constructor tag at element " + n, cell instanceof Con.R2 && cell.tag() == 2);
      Con.R2 cons = (Con.R2) cell;
      check("list head at element " + n + " is an I# constructor", cons.r0 instanceof Con.W1);
      Con.W1 boxed = (Con.W1) cons.r0;
      check("I# tag and payload at element " + n,
          boxed.tag() == 1 && boxed.w0 == n && boxed.info == constructorByName(constructors, "I#"));
      check("cons canonical Info at element " + n,
          cons.info == constructorByName(constructors, ":"));
      allocationBytes += (long) HeapClosureOps.constructorSizeWords(boxed.info) * 8;
      allocationBytes += (long) HeapClosureOps.constructorSizeWords(cons.info) * 8;
      cell = n == 1 ? (Con) cons.r1 : requireCons(cons.r1, n - 1);
    }
    check("list terminates in the source nullary constructor", cell instanceof Con.C0
        && cell.info == nilInfo && cell.tag() == 1);
    check("allocation charge matches every successful I# and cons allocation",
        fiber.allocCounter.get() - allocatedBefore == -allocationBytes);
    check("construction leaves no hidden word arguments", fiber.stackDepthWords() == 0);
    System.out.println("PASS " + checks + " cgrun004 list-constructor execution checks");
  }

  private static Con requireCons(Object value, int n) {
    if (!(value instanceof Con.R2 cons) || cons.tag() != 2) {
      throw new AssertionError("list tail at element " + n + " is not a cons cell");
    }
    return cons;
  }

  private static boolean conByName(Info[] infos, String name, int tag, List<String> reps) {
    Info info = constructorByName(infos, name);
    if (info == null || info.tag != tag || info.fieldCount() != reps.size()
        || !info.hasSemanticFieldReps()) return false;
    for (int i = 0; i < reps.size(); i++) {
      if (!reps.get(i).equals(info.fieldSemanticRep(i))) return false;
    }
    return true;
  }

  private static Info constructorByName(Info[] infos, String name) {
    for (Info info : infos) {
      if (info.name.equals(name) || info.name.endsWith("." + name)) return info;
    }
    return null;
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 1) {
      throw new IllegalArgumentException("usage: NativeListConstructorExecutionCheck ENVELOPE.json");
    }
    execute(Path.of(args[0]));
  }
}
