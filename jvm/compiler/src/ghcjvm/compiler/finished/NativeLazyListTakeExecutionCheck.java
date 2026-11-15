// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Verifies and executes cgrun006's producer-emitted closed take-thunk protocol. */
public final class NativeLazyListTakeExecutionCheck {
  private NativeLazyListTakeExecutionCheck() {}

  private static final String DOC_SHA =
      "9a306449d0b09ad8232f7a7e99669379b9030a058da16f6dda18dcd3292631b8";
  private static final String SOURCE_SHA =
      "8ebf6f7f55e1a67a8c5694ac73b5498c8d16ebc804b2000810850ed9fe5aea82";
  private static int checks;
  private static final List<String> acceptedCarrierMutants = new ArrayList<>();

  private static void check(String label, boolean value) {
    checks++;
    if (!value) throw new AssertionError("FAIL " + label);
  }

  private static String hex(byte[] bytes) throws Exception {
    return java.util.HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static Map<String, Object> object(Object value, String where) {
    try { return Json.obj(value, where); }
    catch (Json.Refused e) { throw new AssertionError(where + ": " + e.getMessage(), e); }
  }

  private static List<Object> array(Object value, String where) {
    try { return Json.arr(value, where); }
    catch (Json.Refused e) { throw new AssertionError(where + ": " + e.getMessage(), e); }
  }

  private static String string(Object value, String where) {
    try { return Json.str(value, where); }
    catch (Json.Refused e) { throw new AssertionError(where + ": " + e.getMessage(), e); }
  }

  private static int number(Object value, String where) {
    try { return Json.num(value, where); }
    catch (Json.Refused e) { throw new AssertionError(where + ": " + e.getMessage(), e); }
  }

  private static String identityKey(Object raw, String where) {
    Map<String, Object> id = object(raw, where);
    return string(id.get("unit"), where + ".unit") + "/"
        + string(id.get("module"), where + ".module") + "/"
        + string(id.get("name"), where + ".name") + "/"
        + string(id.get("ns"), where + ".ns") + "/"
        + (id.containsKey("ord") ? number(id.get("ord"), where + ".ord") : "-");
  }

  private static int slot(List<Object> rows, String unit, String module, String name) {
    List<Integer> matches = new ArrayList<>();
    for (int i = 0; i < rows.size(); i++) {
      Map<String, Object> row = object(rows.get(i), "manifest.statics[" + i + "]");
      if (identityKey(row.get("id"), "static.id").startsWith(
          unit + "/" + module + "/" + name + "/v/")) {
        matches.add(i);
      }
    }
    if (matches.size() != 1) throw new AssertionError("source static slot is not unique: " + name);
    return matches.get(0);
  }

  private static Info[] constructorInfos(List<Object> rows) {
    Info[] infos = new Info[rows.size()];
    for (int i = 0; i < rows.size(); i++) {
      Map<String, Object> row = object(rows.get(i), "manifest.constructors[" + i + "]");
      Map<String, Object> id = object(row.get("id"), "constructor.id");
      List<Object> fields = array(row.get("field_reps"), "constructor.field_reps");
      byte[] lanes = new byte[fields.size()];
      String[] semantic = new String[fields.size()];
      for (int j = 0; j < fields.size(); j++) {
        semantic[j] = string(fields.get(j), "constructor.field_reps[" + j + "]");
        lanes[j] = switch (semantic[j]) {
          case "lifted", "unlifted", "boxed", "addr" -> Abi.REP_REF;
          case "int" -> Abi.REP_INT;
          case "word" -> Abi.REP_WORD;
          case "float" -> Abi.REP_FLOAT;
          case "double" -> Abi.REP_DOUBLE;
          default -> throw new AssertionError("unknown source constructor representation " + semantic[j]);
        };
      }
      infos[i] = Info.constructor(string(id.get("name"), "constructor.name"),
          number(row.get("tag"), "constructor.tag"), lanes, semantic);
    }
    return infos;
  }

  private static Info constructorByName(Info[] infos, String suffix) {
    for (Info info : infos) if (info.name.equals(suffix) || info.name.endsWith("." + suffix)) return info;
    throw new AssertionError("source constructor descriptor missing: " + suffix);
  }

  private static byte[] mutateEnvelope(byte[] original,
      java.util.function.Consumer<Map<String, Object>> mutation) throws Exception {
    Map<String, Object> envelope = object(mutable(Json.parse(original)), "mutant envelope");
    mutation.accept(envelope);
    return Json.render(envelope).getBytes(StandardCharsets.UTF_8);
  }

  private static Object mutable(Object value) {
    if (value instanceof Map<?, ?> source) {
      Map<String, Object> copy = new LinkedHashMap<>();
      for (Map.Entry<?, ?> entry : source.entrySet()) {
        copy.put((String) entry.getKey(), mutable(entry.getValue()));
      }
      return copy;
    }
    if (value instanceof List<?> source) {
      List<Object> copy = new ArrayList<>(source.size());
      for (Object item : source) copy.add(mutable(item));
      return copy;
    }
    return value;
  }

  private static void refuses(String label, byte[] bytes) {
    try {
      ModuleEnvelopeMain.buildEntries(bytes);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      check(label, true);
      return;
    }
    checks++;
    acceptedCarrierMutants.add(label);
  }

  private static Map<String, Object> op(String name, String opcode, String owner, String descriptor) {
    return new HashMap<>(Map.of("op", opcode, "name", name, "owner", owner,
        "descriptor", descriptor));
  }

  private static final class FunctionCode extends Code {
    private Info info;
    private Object[] observed;
    private Object result;

    @Override public int run(int label, Fiber fiber) {
      observed = new Object[] {fiber.r[0], fiber.r[1]};
      fiber.r[0] = result;
      return Abi.RETURN;
    }

    @Override public Info info(int label) { return info; }
  }

  private static final class BoundaryCode extends Code {
    private Info info;
    private Object result;

    @Override public int run(int label, Fiber fiber) {
      result = fiber.r[0];
      return Abi.YIELD;
    }

    @Override public Info info(int label) { return info; }
  }

  private static Class<?> define(String binaryName, byte[] bytes) {
    class GeneratedLoader extends ClassLoader {
      GeneratedLoader() { super(NativeLazyListTakeExecutionCheck.class.getClassLoader()); }
      Class<?> define() { return defineClass(binaryName, bytes, 0, bytes.length); }
    }
    return new GeneratedLoader().define();
  }

  private static void execute(Path path) throws Exception {
    byte[] bytes = Files.readAllBytes(path);
    Map<String, Object> envelope = object(Json.parse(bytes), "envelope");
    check("envelope uses the captured cgrun006 JSTG", DOC_SHA.equals(
        string(envelope.get("doc_sha256"), "envelope.doc_sha256")));
    check("envelope binds the original upstream cgrun006 source", SOURCE_SHA.equals(
        string(envelope.get("source_sha256"), "envelope.source_sha256")));
    List<Object> methodRows = array(envelope.get("methods"), "envelope.methods");
    check("full producer emits the two owner methods and two public entry methods", methodRows.size() == 4);
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    for (Object row : methodRows) methods.add(FinishedModuleReplay.decode(Json.render(row)));
    check("first two methods are the owner's and private THUNK0 entries",
        methods.get(0).binding().name().equals("main_sat")
            && methods.get(0).infos().get(0).kind() == FinishedModuleReplay.InfoKind.THUNK
            && methods.get(1).binding().name().equals("main_sat")
            && methods.get(1).infos().get(0).kind() == FinishedModuleReplay.InfoKind.THUNK
            && methods.get(1).infos().get(0).index() == methods.get(0).infos().get(0).index() + 1);

    List<Object> privateRows = array(envelope.get("private_infos"), "envelope.private_infos");
    check("private Info is exactly one root-allocation row", privateRows.size() == 1);
    Map<String, Object> privateRow = object(privateRows.get(0), "private_infos[0]");
    check("private Info wire owner is the exact public Main.main_sat binding",
        identityKey(privateRow.get("owner"), "private_infos[0].owner").equals(
            "main/Main/main_sat/v/0"));
    Map<String, Object> privateLocal = object(privateRow.get("local"), "private_infos[0].local");
    check("private Info local key stays owner-local with its colliding source name and ordinal",
        !privateLocal.containsKey("unit") && !privateLocal.containsKey("module")
            && string(privateLocal.get("name"), "private_infos[0].local.name").equals("main_sat")
            && number(privateLocal.get("ord"), "private_infos[0].local.ord") == 0);
    check("wire private path is the empty allocation-root path", array(privateRow.get("path"),
        "private_infos[0].path").isEmpty());
    int privateIndex = number(privateRow.get("info_index"), "private_infos[0].info_index");
    int privateLabel = number(privateRow.get("label"), "private_infos[0].label");
    check("private Info index binds to the emitted private method", privateIndex ==
        methods.get(1).infos().get(0).index());
    check("private Info label follows its source private method and owner label",
        privateLabel == methods.get(1).infos().get(0).index()
            && privateLabel > methods.get(0).infos().get(0).index());

    refuses("carrier rejects reserve(4,0) for the one-reference private body", mutateEnvelope(bytes, mutant -> {
      List<Object> rows = array(mutant.get("methods"), "mutant.methods");
      List<Object> code = array(object(rows.get(1), "mutant.private").get("code"), "mutant.private.code");
      int reserve = -1;
      for (int i = 0; i < code.size(); i++) {
        Map<String, Object> row = object(code.get(i), "mutant.code[" + i + "]");
        if ("reserve".equals(row.get("name")) && "invokevirtual".equals(row.get("op"))) reserve = i;
      }
      if (reserve < 3) throw new AssertionError("private reserve geometry missing");
      object(code.get(reserve - 2), "reserve words").put("value", 4);
      object(code.get(reserve - 1), "reserve refs").put("value", 0);
    }));
    refuses("carrier rejects an extra pending REF frame", mutateEnvelope(bytes, mutant -> {
      List<Object> rows = array(mutant.get("methods"), "mutant.methods");
      List<Object> code = array(object(rows.get(1), "mutant.private").get("code"), "mutant.private.code");
      int pushInfo = -1;
      for (int i = 0; i < code.size(); i++) {
        Map<String, Object> row = object(code.get(i), "mutant.code[" + i + "]");
        if ("pushInfo".equals(row.get("name"))) pushInfo = i;
      }
      if (pushInfo < 0) throw new AssertionError("private ApplyFrame push missing");
      code.add(pushInfo + 1, new HashMap<>(Map.of("op", "aload", "slot", 1)));
      code.add(pushInfo + 2, op("ref", "invokestatic", "ghcjvm.rts.ApplyFrame",
          "()Lghcjvm/rts/Info;"));
      code.add(pushInfo + 3, op("pushInfo", "invokevirtual", "ghcjvm.rts.Fiber",
          "(Lghcjvm/rts/Info;)V"));
    }));
    refuses("consumer rejects a private Info rebound to the wrong table index", mutateEnvelope(bytes, mutant -> {
      Map<String, Object> row = object(array(mutant.get("private_infos"), "mutant.private_infos").get(0),
          "mutant.private_infos[0]");
      row.put("info_index", 0);
    }));
    refuses("consumer rejects a private Info owner absent from the emitted source methods",
        mutateEnvelope(bytes, mutant -> {
          Map<String, Object> row = object(array(mutant.get("private_infos"), "mutant.private_infos").get(0),
              "mutant.private_infos[0]");
          object(row.get("owner"), "private_infos[0].owner").put("module", "Elsewhere");
        }));
    refuses("consumer rejects a private Info label that disagrees with the emitted method",
        mutateEnvelope(bytes, mutant -> object(
            array(mutant.get("private_infos"), "mutant.private_infos").get(0),
            "mutant.private_infos[0]").put("label", 0)));
    check("binary consumer accepts a structurally valid path value; source-path proof stays in the producer",
        !ModuleEnvelopeMain.buildEntries(mutateEnvelope(bytes, mutant -> object(
            array(mutant.get("private_infos"), "mutant.private_infos").get(0),
            "mutant.private_infos[0]").put("path", List.of(0)))).isEmpty());

    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(bytes);
    String classEntry = string(envelope.get("class"), "envelope.class") + ".class";
    byte[] classBytes = entries.get(classEntry);
    check("mechanical consumer emits this source module class", classBytes != null);
    ClassModel model = ClassFile.of().parse(classBytes);
    var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
            model.superclass().orElseThrow().asSymbol()))
            .orElse(ClassHierarchyResolver.defaultResolver())));
    check("source-produced owner/private methods verify as JVM classfile", verifier.verify(model).isEmpty());

    Map<String, Object> manifest = object(envelope.get("manifest"), "manifest");
    Info[] constructors = constructorInfos(array(manifest.get("constructors"), "manifest.constructors"));
    Info intInfo = constructorByName(constructors, "I#");
    Info listInfo = constructorByName(constructors, ":");
    check("I# and list descriptors preserve source tags and field layouts",
        intInfo.tag == 1 && intInfo.fieldCount() == 1 && intInfo.fieldRep(0) == Abi.REP_INT
            && listInfo.tag == 2 && listInfo.fieldCount() == 2
            && listInfo.fieldRep(0) == Abi.REP_REF && listInfo.fieldRep(1) == Abi.REP_REF);

    List<Object> staticRows = array(manifest.get("statics"), "manifest.statics");
    int lengthSlot = slot(staticRows, "ghc-internal", "GHC.Internal.Data.Foldable", "length");
    int dictionarySlot = slot(staticRows, "ghc-internal", "GHC.Internal.Data.Foldable", "$fFoldableList");
    int takeSlot = slot(staticRows, "ghc-internal", "GHC.Internal.List", "take");
    int cycleSlot = slot(staticRows, "main", "Main", "ones1");
    check("captured take operand resolves to its own recursive static slot", cycleSlot >= 0);

    FunctionCode lengthCode = new FunctionCode();
    lengthCode.info = Info.blockWithFormal(lengthCode, 0, Abi.FUNCTION, "length-protocol-sink",
        0, 2, 2, 0, 0);
    FunctionCode takeCode = new FunctionCode();
    takeCode.info = Info.blockWithFormal(takeCode, 0, Abi.FUNCTION, "take-protocol-sink",
        0, 2, 2, 0, 0);
    Object[] statics = new Object[staticRows.size()];
    Object dictionary = new Object();
    Object cycleTail = new Object();
    statics[lengthSlot] = lengthCode.info;
    statics[dictionarySlot] = dictionary;
    statics[takeSlot] = takeCode.info;
    statics[cycleSlot] = cycleTail;
    Class<?> generated = define(classEntry.substring(0, classEntry.length() - 6).replace('/', '.'), classBytes);
    Object module = generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], statics, constructors);
    check("generated module is executable RTS Code", module instanceof Code);
    Field infosField = generated.getDeclaredField("infos");
    infosField.setAccessible(true);
    Info[] infos = (Info[]) infosField.get(module);
    check("module constructor installs the exact private thunk Info", privateIndex < infos.length
        && infos[privateIndex] != null && infos[privateIndex].code == module
        && infos[privateIndex].label == methods.get(1).infos().get(0).index());

    Fiber ownerFiber = new Fiber(1024L, 128, false);
    long beforeOwner = ownerFiber.allocCounter.get();
    int ownerStatus = (int) generated.getMethod("run", int.class, Fiber.class)
        .invoke(module, methods.get(0).infos().get(0).index(), ownerFiber);
    check("owner returns via generic REF apply", ownerStatus == Abi.RETURN);
    check("owner applies length to its source dictionary and leaves one argument pending",
        ownerFiber.r[0] instanceof Pap pap && pap.arityLeft == 1
            && pap.refCount() == 1 && pap.refAt(0) == dictionary);
    check("owner does not allocate the private I# before forcing the thunk",
        ownerFiber.allocCounter.get() == beforeOwner);
    check("owner leaves exactly the source ApplyFrame above its private thunk",
        ownerFiber.topInfo() == ApplyFrame.ref() && ownerFiber.framesPushed == 1);
    check("owner's pending argument is an ordinary closed Thunk with the private source Info",
        ownerFiber.popR() == ApplyFrame.ref());
    Object rawThunk = ownerFiber.popR();
    check("owner queues an ordinary Thunk value", rawThunk instanceof Thunk);
    Thunk thunk = (Thunk) rawThunk;
    check("owner queues the source private Info at the exact index", thunk.info == infos[privateIndex]);
    check("owner's private thunk is dynamic and closed", !thunk.caf
        && thunk.words().length == 0 && thunk.refs().length == 0);

    Fiber privateFiber = new Fiber(1024L, 128, false);
    privateFiber.yieldToScheduler = true;
    takeCode.result = cycleTail;
    BoundaryCode boundaryCode = new BoundaryCode();
    boundaryCode.info = Info.block(boundaryCode, 0, Abi.RETURN_POINT, "test-boundary",
        0, 0, 0, 0);
    check("test return boundary reserves one explicit frame slot", privateFiber.reserve(0, 1));
    privateFiber.pushInfo(boundaryCode.info);
    privateFiber.r[0] = thunk;
    int enter = thunk.enter(privateFiber);
    check("forcing the owner's thunk enters the actual private source method", enter == Abi.CONTINUE
        && privateFiber.next == infos[privateIndex]
        && privateFiber.topInfo() == ghcjvm.rts.ThunkUpdate.frame());
    long beforePrivate = privateFiber.allocCounter.get();
    int privateStatus = Dispatcher.run(privateFiber);
    check("private method reaches the take application through explicit REF apply", privateStatus == Abi.YIELD);
    check("private method charges exactly one successful source I# allocation",
        privateFiber.allocCounter.get() - beforePrivate == -16L);
    check("take receives the source count constructor and the exact captured cycle slot",
        takeCode.observed != null && takeCode.observed.length == 2
            && takeCode.observed[0] instanceof Con.W1 boxed
            && boxed.info == intInfo && boxed.tag() == 1 && boxed.w0 == 13
            && takeCode.observed[1] == cycleTail);
    check("apply and thunk UPDATE frames both return through the explicit stack",
        privateFiber.framesPushed == 3 && privateFiber.topInfo() == boundaryCode.info);
    check("private method leaves no raw count or list argument on the explicit stack",
        privateFiber.stackDepthWords() == 0 && privateFiber.stackDepthRefs() == 1);
    check("test boundary receives the result published by the real thunk UPDATE frame",
        boundaryCode.result == cycleTail && thunk.stateAcquire() == Thunk.INDIRECTION
            && thunk.payload() == cycleTail);
    check("carrier rejects every targeted mutation; accepted=" + acceptedCarrierMutants,
        acceptedCarrierMutants.isEmpty());
    System.out.println("PASS " + checks + " cgrun006 generated lazy-list-take protocol checks");
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 1) throw new IllegalArgumentException(
        "usage: NativeLazyListTakeExecutionCheck ENVELOPE.json");
    execute(Path.of(args[0]));
  }
}
