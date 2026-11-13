// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HeapClosureOps;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.HexFormat;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** Executes two source-derived constructor workers with synthetic component labels. */
public final class NativeConstructorWorkerExecutionCheck {
  private NativeConstructorWorkerExecutionCheck() {}

  private static final String JSTG_SHA =
      "6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e";
  private static final String SOURCE_SHA =
      "99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6";

  private static int checks;

  private static void check(String label, boolean value) {
    checks++;
    if (!value) throw new AssertionError("FAIL " + label);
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

  private static String sha256(byte[] bytes) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static FinishedModuleReplay.Binding binding(Object value, String where) {
    Map<String, Object> row = object(value, where);
    Object ordValue = row.get("ord");
    Integer ord = ordValue == null ? null : number(ordValue, where + ".ord");
    Object parentValue = row.get("parent");
    String parent = parentValue == null ? null : string(parentValue, where + ".parent");
    return new FinishedModuleReplay.Binding(string(row.get("entity"), where + ".entity"),
        string(row.get("unit"), where + ".unit"), string(row.get("module"), where + ".module"),
        string(row.get("name"), where + ".name"), string(row.get("ns"), where + ".ns"),
        ord, parent);
  }

  private static byte repCode(String rep) {
    return switch (rep) {
      case "lifted", "addr", "boxed", "unlifted" -> Abi.REP_REF;
      case "int" -> Abi.REP_INT;
      case "word", "word64", "int64" -> Abi.REP_WORD;
      case "float" -> Abi.REP_FLOAT;
      case "double" -> Abi.REP_DOUBLE;
      default -> throw new AssertionError("unsupported fixture constructor rep " + rep);
    };
  }

  private record ConstructorTable(List<FinishedModuleReplay.Binding> bindings,
      List<ConstructorLayoutContext> layouts, Info[] infos,
      Map<FinishedModuleReplay.Binding, Integer> indexes) {}

  private static ConstructorTable constructors(Map<String, Object> doc) {
    List<Object> rows = array(doc.get("constructors"), "source.constructors");
    List<FinishedModuleReplay.Binding> bindings = new ArrayList<>();
    List<ConstructorLayoutContext> layouts = new ArrayList<>();
    Info[] infos = new Info[rows.size()];
    Map<FinishedModuleReplay.Binding, Integer> indexes = new HashMap<>();
    for (int i = 0; i < rows.size(); i++) {
      Map<String, Object> row = object(rows.get(i), "source.constructors[" + i + "]");
      FinishedModuleReplay.Binding id = binding(row.get("id"), "constructor.id");
      int tag = number(row.get("tag"), "constructor.tag");
      List<Object> rawReps = array(row.get("field_reps"), "constructor.field_reps");
      List<String> reps = rawReps.stream().map(rep -> string(rep, "constructor.field_rep")).toList();
      byte[] lanes = new byte[reps.size()];
      for (int j = 0; j < reps.size(); j++) lanes[j] = repCode(reps.get(j));
      infos[i] = Info.constructor(id.module() + "." + id.name(), tag, lanes,
          reps.toArray(String[]::new));
      bindings.add(id);
      layouts.add(new ConstructorLayoutContext(id, tag, reps));
      if (indexes.put(id, i) != null) throw new AssertionError("duplicate constructor identity in source table");
    }
    return new ConstructorTable(List.copyOf(bindings), List.copyOf(layouts), infos, Map.copyOf(indexes));
  }

  /** Full source binding identity to the direct worker's constructor identity and formals. */
  private record LocalKey(String entity, String name, String ns, Integer ord, String parent) {}

  private record Worker(FinishedModuleReplay.Binding binding,
      FinishedModuleReplay.Binding constructor, List<LocalKey> formals) {}

  private static LocalKey localKey(Object value, String where) {
    Map<String, Object> row = object(value, where);
    Object ordValue = row.get("ord");
    Integer ord = ordValue == null ? null : number(ordValue, where + ".ord");
    Object parentValue = row.get("parent");
    String parent = parentValue == null ? null : string(parentValue, where + ".parent");
    return new LocalKey(string(row.get("entity"), where + ".entity"),
        string(row.get("name"), where + ".name"), string(row.get("ns"), where + ".ns"), ord, parent);
  }

  private static Map<FinishedModuleReplay.Binding, Worker> sourceWorkers(
      Map<String, Object> doc) {
    Map<FinishedModuleReplay.Binding, Worker> result = new HashMap<>();
    for (Object groupValue : array(doc.get("bindings"), "source.bindings")) {
      Map<String, Object> group = object(groupValue, "source.bindingGroup");
      if (!"bind".equals(group.get("kind")) || !Boolean.FALSE.equals(group.get("rec"))) continue;
      for (Object bindValue : array(group.get("binds"), "bindingGroup.binds")) {
        Map<String, Object> row = object(bindValue, "bindingGroup.bind");
        FinishedModuleReplay.Binding entry = binding(object(row.get("binder"), "binder").get("id"), "binder.id");
        Map<String, Object> rhs = object(row.get("rhs"), "binding.rhs");
        if (!List.of("lifted").equals(array(object(row.get("binder"), "binder").get("reps"), "binder.reps"))
            || !"closure".equals(rhs.get("kind")) || !"reentrant".equals(rhs.get("update"))
            || !"dont-care".equals(rhs.get("ccs"))
            || !array(rhs.get("free"), "closure.free").isEmpty()
            || !List.of("lifted").equals(array(rhs.get("type_reps"), "closure.type_reps"))) continue;
        List<Object> rawFormals = array(rhs.get("args"), "closure.args");
        if (rawFormals.size() < 1 || rawFormals.size() > 2) continue;
        List<LocalKey> formals = new ArrayList<>();
        boolean valid = true;
        for (Object rawFormal : rawFormals) {
          Map<String, Object> formal = object(rawFormal, "closure.formal");
          if (!List.of("lifted").equals(array(formal.get("reps"), "formal.reps"))) valid = false;
          formals.add(localKey(formal.get("id"), "formal.id"));
        }
        Map<String, Object> body = object(rhs.get("body"), "closure.body");
        if (!"con".equals(body.get("e")) || !array(body.get("arg_reps"), "body.arg_reps").isEmpty()) valid = false;
        List<Object> actuals = array(body.get("args"), "body.args");
        if (actuals.size() != formals.size()) valid = false;
        for (int i = 0; i < Math.min(actuals.size(), formals.size()); i++) {
          Map<String, Object> actual = object(actuals.get(i), "body.arg");
          if (!actual.containsKey("var") || !formals.get(i).equals(localKey(actual.get("var"), "actual.var"))) valid = false;
        }
        if (!valid) continue;
        FinishedModuleReplay.Binding constructor = binding(body.get("con"), "body.con");
        if (result.put(entry, new Worker(entry, constructor, List.copyOf(formals))) != null) {
          throw new AssertionError("duplicate source constructor worker identity");
        }
      }
    }
    return Map.copyOf(result);
  }

  private static List<FinishedModuleReplay.Op> ops(FinishedModuleReplay.FinishedMethod method) {
    return method.code();
  }

  private static int selectedConstructorIndex(FinishedModuleReplay.FinishedMethod method) {
    List<FinishedModuleReplay.Op> code = ops(method);
    for (int i = 0; i + 2 < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.FieldOp field
          && field.owner().equals(method.owner()) && field.name().equals("cons")
          && field.descriptor().equals("[Lghcjvm/rts/Info;")
          && code.get(i + 1) instanceof FinishedModuleReplay.LdcIntOp index
          && code.get(i + 2) instanceof FinishedModuleReplay.ArrayOp arrayOp
          && arrayOp.op().equals("aaload")) return index.value();
    }
    throw new AssertionError("method has no source constructor-table read");
  }

  private static Class<?> define(String binaryName, byte[] bytes) {
    class GeneratedLoader extends ClassLoader {
      GeneratedLoader() { super(NativeConstructorWorkerExecutionCheck.class.getClassLoader()); }
      Class<?> define() { return defineClass(binaryName, bytes, 0, bytes.length); }
    }
    return new GeneratedLoader().define();
  }

  private static void execute(Path sourcePath, Path haskellPath, Path methodsPath0, Path methodsPath1)
      throws Exception {
    byte[] sourceBytes = Files.readAllBytes(sourcePath);
    check("actual captured cgrun007 JSTG input hash is pinned", sha256(sourceBytes).equals(JSTG_SHA));
    check("original cgrun007 Haskell fixture hash is pinned",
        sha256(Files.readAllBytes(haskellPath)).equals(SOURCE_SHA));
    Map<String, Object> source = object(Json.parse(sourceBytes), "source");
    ConstructorTable table = constructors(source);
    Map<FinishedModuleReplay.Binding, Worker> sourceWorkers = sourceWorkers(source);
    List<FinishedModuleReplay.FinishedMethod> methods = List.of(
        FinishedModuleReplay.decode(Files.readString(methodsPath0)),
        FinishedModuleReplay.decode(Files.readString(methodsPath1)));
    List<FinishedModuleReplay.Binding> methodBindings = methods.stream()
        .map(FinishedModuleReplay.FinishedMethod::binding).toList();
    check("two source-derived method files decode", methods.size() == 2);
    check("component labels are explicit synthetic 0 and 1", methods.get(0).infos().get(0).index() == 0
        && methods.get(1).infos().get(0).index() == 1);
    check("both direct workers are present in the original JSTG", methods.stream()
        .allMatch(method -> sourceWorkers.containsKey(method.binding())));
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      check("method provenance binds the captured JSTG and original Haskell bytes",
          method.docHash().equals(JSTG_SHA) && method.srcHash().equals(SOURCE_SHA));
      FinishedModuleReplay.verify(method, methods);
      Worker worker = sourceWorkers.get(method.binding());
      int constructorIndex = selectedConstructorIndex(method);
      Integer expectedIndex = table.indexes().get(worker.constructor());
      check("generated constructor index joins exact source DataCon identity",
          expectedIndex != null && constructorIndex == expectedIndex);
      if (expectedIndex != null) {
        ConstructorLayoutContext layout = table.layouts().get(expectedIndex);
        check("source constructor layout matches ordered lifted worker formals",
            layout.identity().equals(worker.constructor()) && layout.fieldReps().size() == worker.formals().size()
                && layout.fieldReps().stream().allMatch("lifted"::equals)
                && table.infos()[expectedIndex].tag == layout.tag());
      }
      check("method is a lifted FUNCTION with source arity",
          method.infos().size() == 1 && method.infos().get(0).kind() == FinishedModuleReplay.InfoKind.FUNCTION
              && method.infos().get(0).formalArity() == worker.formals().size()
              && method.infos().get(0).incomingW() == 0
              && method.infos().get(0).incomingR() == worker.formals().size());
    }
    ModuleCodeWriter.ModuleSpec spec = new ModuleCodeWriter.ModuleSpec("hs.main.Main",
        methods, methodBindings, List.of(), List.of(), List.of(), 0, "Main", table.bindings(),
        List.of(), List.of(), List.of(), table.layouts());
    byte[] bytes = ModuleCodeWriter.buildCollection(spec);
    ClassModel model = ClassFile.of().parse(bytes);
    var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
            model.superclass().orElseThrow().asSymbol()))
            .orElse(ClassHierarchyResolver.defaultResolver())));
    var errors = verifier.verify(model);
    check("synthetic component class verifies", errors.isEmpty());
    Class<?> generated = define("hs.main.Main", bytes);
    Object module = generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], table.infos());
    var run = generated.getMethod("run", int.class, Fiber.class);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      Worker worker = sourceWorkers.get(method.binding());
      int constructorIndex = selectedConstructorIndex(method);
      Object[] inputs = new Object[worker.formals().size()];
      Fiber fiber = new Fiber(1024L, 128, false);
      for (int i = 0; i < 64; i++) fiber.r[i] = new Object();
      for (int i = 0; i < inputs.length; i++) {
        inputs[i] = new Object();
        fiber.r[i] = inputs[i];
      }
      long before = fiber.allocCounter.get();
      int status = (int) run.invoke(module, method.infos().get(0).index(), fiber);
      Info expectedInfo = table.infos()[constructorIndex];
      check("worker returns Abi.RETURN", status == Abi.RETURN);
      check("worker result is published in Fiber.r0", fiber.r[0] instanceof Con);
      Con result = (Con) fiber.r[0];
      check("worker result uses the source constructor Info/tag",
          result.info == expectedInfo && result.tag() == expectedInfo.tag
              && expectedInfo.fieldCount() == inputs.length && !result.isGuestStatic());
      if (inputs.length == 1) {
        check("Leaf worker allocates Con.R1 with exact lifted field",
            result instanceof Con.R1 cell && cell.r0 == inputs[0]);
      } else {
        check("Branch worker allocates Con.R2 with source-ordered lifted fields",
            result instanceof Con.R2 cell && cell.r0 == inputs[0] && cell.r1 == inputs[1]);
      }
      check("worker clears stale reference registers after publication",
          fiber.r[1] == null && java.util.Arrays.stream(fiber.r, 2, fiber.r.length).allMatch(x -> x == null));
      long charge = (long) HeapClosureOps.constructorSizeWords(expectedInfo) * 8;
      check("worker charges constructor bytes only after successful construction",
          fiber.allocCounter.get() - before == -charge);
      check("worker leaves explicit Haskell stacks unchanged",
          fiber.stackDepthWords() == 0 && fiber.stackDepthRefs() == 0);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 4) throw new IllegalArgumentException(
        "usage: NativeConstructorWorkerExecutionCheck Main.jstg.json cgrun007.hs method-0.json method-1.json");
    execute(Path.of(args[0]), Path.of(args[1]), Path.of(args[2]), Path.of(args[3]));
    System.out.println("PASS " + checks + " synthetic cgrun007 constructor-worker execution checks");
  }
}
