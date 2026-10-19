// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.Instruction;
import java.lang.reflect.Method;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.attribute.BasicFileAttributes;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * Synthetic component regression for the additive collection/Codegen glue.
 * Uses real Reader, Admission, bridge, Codegen, class loading and Fiber; the
 * two test-local bodies are not a Haskell capture or installed-CLI oracle.
 * Fixed independent 22-op plan templates retain existing v1 bank/RETURN2.
 * Checks both real methods, unchanged ordered six-key receipts for ONE final
 * class, complete consumption and fresh retry, and dual-sidecar refusals.
 * The narrow Main refusal probe preserves owned prior output and requires the
 * wrong-second-target diagnostic; it is not a general atomic-move proof.
 *
 * <p>Run the assembled strict Java25 Check with ONE absolute caller-owned
 * writable output-parent argument. Exclusive child creation and finally
 * cleanup never reuse/delete an existing child. The outer qualified controller
 * owns resource admission, no-network sandbox and whole-tree bounds. No child
 * process, frontend, native compiler or complete executable JAR is launched.
 *
 * <p>Requires Root's new six-argument Codegen constructor, collection receipt
 * and PlanCollectionBridge port; this source base alone predates that port.
 * Actual javac/class replay/filesystem/Main execution remains UNRUN under HOLD.
 */
public final class PlanCollectionGlueCheck {
  private PlanCollectionGlueCheck() {}

  private static final int DECLARED = 70;
  private static final String SOURCE = "a".repeat(64); // Component assertion, not source provenance.
  private static final String OWNER = "hs/main/Main";
  private static final String WRONG_SECOND = "method plan targets b9 but the admitted binding resolves to b1";
  private static final Set<String> RECEIPT_KEYS = Set.of("class_sha256", "emitted_class",
      "plan_receipt_schema", "plan_sha256", "source_sha256", "worker");
  private static final long[][] INPUTS = {
      {0, 0}, {1, 2}, {2, 1}, {-7, 11}, {Long.MAX_VALUE, 1},
      {Long.MIN_VALUE, -1}, {Long.MIN_VALUE, Long.MAX_VALUE}, {Long.MAX_VALUE, Long.MIN_VALUE}};
  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    System.out.println((ok ? "PASS " : "FAIL ") + name);
    if (!ok) failures++;
  }

  private static byte[] utf8(String text) {
    return text.getBytes(StandardCharsets.UTF_8);
  }

  private static String sha(byte[] bytes) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static Map<String, Object> global(String name, int ordinal) {
    return Map.of("entity", "binding", "module", "Main", "name", name,
        "ns", "v", "ord", ordinal, "unit", "main");
  }

  private static Map<String, Object> local(String name, int ordinal) {
    return Map.of("entity", "binding", "name", name, "ns", "v", "ord", ordinal);
  }

  private static Map<String, Object> binding(String name, int ordinal, String primitive) {
    var x = local("x", 0);
    var y = local("y", 1);
    return Map.of("binder", Map.of("exported", false, "id", global(name, ordinal), "reps", List.of("lifted")),
        "rhs", Map.of("args", List.of(Map.of("id", x, "reps", List.of("int")), Map.of("id", y, "reps", List.of("int"))),
            "body", Map.of("args", List.of(Map.of("var", x), Map.of("var", y)), "e", "op",
                "op", Map.of("k", "primop", "name", primitive), "result_reps", List.of("int")),
            "ccs", "dont-care", "free", List.of(), "kind", "closure", "type_reps", List.of("int"), "update", "reentrant"));
  }

  private static byte[] document(boolean second) {
    List<Object> bindings = new ArrayList<>();
    bindings.add(Map.of("binds", List.of(binding("rawAdd", 7, "+#")), "kind", "bind", "rec", false));
    if (second) bindings.add(Map.of("binds", List.of(binding("rawSub", 8, "-#")), "kind", "bind", "rec", false));
    Map<String, Object> top = new TreeMap<>();
    top.put("bindings", bindings);
    top.put("constructors", List.of());
    top.put("externals", List.of());
    top.put("format", "jstg");
    top.put("interface", Map.of("hash", "0".repeat(32), "imports", List.of()));
    top.put("module", Map.of("name", "Main", "unit", "main"));
    top.put("opt", "-O1");
    top.put("opt_flags", List.of());
    top.put("producer", Map.of("frontend", "synthetic PlanCollectionGlueCheck; NOT capture", "ghc", "9.14"));
    top.put("profile", Map.of("jstg_abi", "jstg-2.2-draft", "machine_model", "jvm64",
        "profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14", "word_bits", 64));
    top.put("requires", List.of());
    top.put("tycons", List.of());
    top.put("version", "2.2-draft");
    return utf8(Json.render(top));
  }

  private static Map<String, Object> op(String name) {
    return Map.of("op", name);
  }

  /** Literal physical template; no producer/Plan encoding helper builds it. */
  private static List<Object> code(String arithmetic) {
    var get = Map.of("descriptor", "[J", "name", "w", "op", "getfield", "owner", "ghcjvm/rts/Fiber");
    return List.of(Map.of("initialized", List.of(0, 1), "name", "entry", "op", "label"),
        Map.of("op", "aload", "slot", 1), get, Map.of("op", "ldc_int", "value", 0), op("laload"), Map.of("op", "lstore", "slot", 2),
        Map.of("op", "aload", "slot", 1), get, Map.of("op", "ldc_int", "value", 1), op("laload"), Map.of("op", "lstore", "slot", 4),
        Map.of("op", "lload", "slot", 2), Map.of("op", "lload", "slot", 4), op(arithmetic), Map.of("op", "lstore", "slot", 6),
        Map.of("op", "aload", "slot", 1), get, Map.of("op", "ldc_int", "value", 0), Map.of("op", "lload", "slot", 6),
        op("lastore"), Map.of("op", "ldc_int", "value", 2), op("ireturn"));
  }

  private static String plan(String docHash, String workerName, String method, String arithmetic) {
    var worker = Map.of("module", "Main", "name", workerName, "ns", "v", "unit", "main");
    Map<String, Object> p = new TreeMap<>();
    p.put("admission", Map.of("doc_sha256", docHash, "gate", "native-plan-v1", "source_sha256", SOURCE, "worker", worker));
    p.put("code", code(arithmetic));
    p.put("descriptor", "(Lghcjvm/rts/Fiber;)I");
    p.put("doc_sha256", docHash);
    p.put("limits", Map.of("max_instructions", 64, "max_labels", 16, "max_slots", 16));
    p.put("method", Map.of("name", method, "owner", OWNER));
    p.put("plan_schema", 1);
    p.put("profile", "mplan-blockInt-v1");
    p.put("regions", List.of());
    p.put("reserved", List.of(Map.of("cat", 1, "role", "receiver", "slot", 0, "type", "ref"),
        Map.of("cat", 1, "role", "fiber", "slot", 1, "type", "ref")));
    p.put("slots", List.of(Map.of("cat", 2, "start", 2, "type", "long"), Map.of("cat", 2, "start", 4, "type", "long"),
        Map.of("cat", 2, "start", 6, "type", "long")));
    p.put("source_meta", Map.of());
    p.put("source_sha256", SOURCE);
    p.put("worker", worker);
    return Json.render(p);
  }

  private record Fixture(Path path, byte[] bytes, Doc doc, String first, String second, byte[] wire) {}

  private static Fixture fixture(Path root, String name, boolean second, String secondLabel) throws Exception {
    Path dir = Files.createDirectory(root.resolve(name));
    Path path = dir.resolve("Main.jstg.json");
    byte[] bytes = document(second);
    String first = plan(sha(bytes), "rawAdd", "b0", "ladd");
    String last = plan(sha(bytes), "rawSub", secondLabel, "lsub");
    byte[] wire = utf8(Json.render(Map.of("method_plan_collection_schema", 1, "plans", List.of(first, last))));
    Files.write(path, bytes);
    // Literal filename independently checks the bridge's path convention.
    Files.write(dir.resolve("Main.plans.json"), wire);
    return new Fixture(path, bytes, Reader.read(bytes), first, last, wire);
  }

  private enum ProjectionCase { STRING_SHADOW, CLOSURE_SHADOW, UNRELATED_STRING }

  /** Real Reader input: original selected ord ABSENT, distinct shadow ord0. */
  private static Fixture projectionFixture(Path root, String name, ProjectionCase kind) throws Exception {
    Map<String, Object> top = new TreeMap<>(Json.obj(Json.parse(document(true)), "test document"));
    List<Object> groups = new ArrayList<>(Json.arr(top.get("bindings"), "test bindings"));
    Map<String, Object> group = Json.obj(groups.get(0), "first group");
    Map<String, Object> firstBind = new TreeMap<>(Json.obj(Json.arr(group.get("binds"), "first binds").get(0), "first bind"));
    Map<String, Object> binder = new TreeMap<>(Json.obj(firstBind.get("binder"), "first binder"));
    Map<String, Object> id = new TreeMap<>(Json.obj(binder.get("id"), "first id"));
    id.remove("ord");
    binder.put("id", id);
    firstBind.put("binder", binder);
    groups.set(0, Map.of("binds", List.of(firstBind), "kind", "bind", "rec", false));
    Map<String, Object> shadow = new TreeMap<>(id);
    shadow.put("ord", 0);
    if (kind == ProjectionCase.UNRELATED_STRING) shadow.put("name", "unrelatedText");
    if (kind == ProjectionCase.CLOSURE_SHADOW) {
      Map<String, Object> closure = new TreeMap<>(firstBind);
      closure.put("binder", Map.of("exported", false, "id", shadow, "reps", List.of("lifted")));
      groups.add(Map.of("binds", List.of(closure), "kind", "bind", "rec", false));
    } else {
      groups.add(Map.of("binder", Map.of("exported", false, "id", shadow, "reps", List.of("addr")),
          "bytes", "61", "kind", "string"));
    }
    top.put("bindings", groups);
    byte[] bytes = utf8(Json.render(top));
    Doc doc = Reader.read(bytes); // Must succeed BEFORE the expected bridge refusal.
    BindGroup primary = (BindGroup) doc.bindings().get(0);
    Jstg.Ident selected = primary.binds().get(0).binder().id();
    Item lastItem = doc.bindings().get(2);
    Jstg.Ident recordedShadow = switch (lastItem) {
      case BindGroup closure -> closure.binds().get(0).binder().id();
      case Jstg.StringItem string -> string.binder().id();
    };
    boolean sameProjection = selected.unit().equals(recordedShadow.unit())
        && selected.module().equals(recordedShadow.module()) && selected.name().equals(recordedShadow.name())
        && selected.ns().equals(recordedShadow.ns());
    if (selected.ord() != -1 || recordedShadow.ord() != 0 || selected.key().equals(recordedShadow.key())
        || sameProjection != (kind != ProjectionCase.UNRELATED_STRING)) {
      throw new AssertionError("invalid absent-versus-zero projection fixture");
    }
    Path dir = Files.createDirectory(root.resolve(name));
    Path path = dir.resolve("Main.jstg.json");
    String first = plan(sha(bytes), "rawAdd", "b0", "ladd");
    String second = plan(sha(bytes), "rawSub", "b1", "lsub");
    byte[] wire = utf8(Json.render(Map.of("method_plan_collection_schema", 1, "plans", List.of(first, second))));
    Files.write(path, bytes);
    Files.write(dir.resolve("Main.plans.json"), wire);
    return new Fixture(path, bytes, doc, first, second, wire);
  }

  private static void projectionChecks(Path root) throws Exception {
    Fixture string = projectionFixture(root, "ordinal string shadow", ProjectionCase.STRING_SHADOW);
    check("unreferenced StringItem ord0 shadows selected absent ordinal", refuses(
        () -> PlanCollectionBridge.select(string.path(), string.bytes()), "ambiguous projection across all top-level binders"));
    Fixture closure = projectionFixture(root, "ordinal closure shadow", ProjectionCase.CLOSURE_SHADOW);
    check("two closure projections retain legacy ambiguity refusal", refuses(
        () -> PlanCollectionBridge.select(closure.path(), closure.bytes()), "ambiguous binding main:Main:rawAdd:v"));
    Fixture unrelated = projectionFixture(root, "unrelated string binder", ProjectionCase.UNRELATED_STRING);
    PlanCollectionBridge.Selected selection = PlanCollectionBridge.select(unrelated.path(), unrelated.bytes());
    check("unrelated StringItem permits both original selections", selection != null && selection.members().size() == 2
        && selection.members().get(0).plan().worker().name().equals("rawAdd")
        && selection.members().get(1).plan().worker().name().equals("rawSub"));
  }

  private record Context(Admission admission, Doc doc, Map<String, Verdict> verdicts) {}

  private static Context admitted(Doc doc) {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          Verdict v = admission.admitBind(doc, bind);
          if (v.refusal() != null) throw new IllegalStateException("test body not admitted: " + v.refusal());
          verdicts.put(v.id().key(), v);
        }
      }
    }
    return new Context(admission, doc, verdicts);
  }

  private static Codegen generator(Context context, PlanCollectionBridge.Selected selected) {
    return new Codegen(context.admission(), context.doc(), context.verdicts(), null, null, selected);
  }

  @FunctionalInterface
  private interface Attempt { void run() throws Exception; }

  private static boolean refuses(Attempt attempt, String cause) throws Exception {
    try {
      attempt.run();
      return false;
    } catch (Codegen.Failure refusal) {
      return refusal.getMessage().contains(cause);
    }
  }

  private static long methodCount(byte[] cls, String name) {
    return ClassFile.of().parse(cls).methods().stream().filter(m -> m.methodName().stringValue().equals(name)).count();
  }

  private static long opcodeCount(byte[] cls, String method, Opcode opcode) {
    MethodModel body = ClassFile.of().parse(cls).methods().stream()
        .filter(m -> m.methodName().stringValue().equals(method)).findFirst().orElseThrow();
    return body.code().orElseThrow().elementStream()
        .filter(e -> e instanceof Instruction instruction && instruction.opcode() == opcode).count();
  }

  private static final class BytesLoader extends ClassLoader {
    BytesLoader() { super(PlanCollectionGlueCheck.class.getClassLoader()); }
    Class<?> define(byte[] bytes) { return defineClass(null, bytes, 0, bytes.length); }
  }

  private static void runMethods(Class<?> cls) throws Exception {
    Object self = cls.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
    for (int label = 0; label < 2; label++) {
      Method method = cls.getDeclaredMethod("b" + label, Fiber.class);
      method.setAccessible(true);
      for (int i = 0; i < INPUTS.length; i++) {
        long left = INPUTS[i][0], right = INPUTS[i][1];
        BigInteger a = BigInteger.valueOf(left), b = BigInteger.valueOf(right);
        long expected = (label == 0 ? a.add(b) : a.subtract(b)).longValue();
        Fiber fiber = new Fiber(1L << 20, 1024, false);
        fiber.w[0] = left;
        fiber.w[1] = right;
        Object status = method.invoke(self, fiber);
        check("real b" + label + " Integer modulo observation " + i,
            Integer.valueOf(2).equals(status) && fiber.w[0] == expected);
      }
    }
  }

  private static byte[] checkReceipts(Codegen cg, byte[] cls, Fixture fixture) throws Exception {
    byte[] raw = cg.planCollectionReceipt(cls);
    Map<String, Object> wrapper = Json.obj(Json.parse(raw), "collection receipt");
    List<Object> rows = Json.arr(wrapper.get("receipts"), "receipts");
    check("receipt wrapper exact keys/order/count", wrapper.keySet().equals(Set.of("method_plan_collection_receipt_schema", "receipts"))
        && Integer.valueOf(1).equals(wrapper.get("method_plan_collection_receipt_schema")) && rows.size() == 2);
    String[] members = {fixture.first(), fixture.second()};
    String[] names = {"rawAdd", "rawSub"};
    for (int i = 0; i < 2; i++) {
      Map<String, Object> receipt = Json.obj(rows.get(i), "member receipt");
      check("receipt " + i + " unchanged six keys/schema", receipt.keySet().equals(RECEIPT_KEYS)
          && Integer.valueOf(1).equals(receipt.get("plan_receipt_schema")));
      check("receipt " + i + " original worker and source", Json.obj(receipt.get("worker"), "worker")
          .equals(Map.of("module", "Main", "name", names[i], "ns", "v", "unit", "main"))
          && SOURCE.equals(receipt.get("source_sha256")));
      check("receipt " + i + " exact original member hash/order", sha(utf8(members[i])).equals(receipt.get("plan_sha256")));
      check("receipt " + i + " same FINAL class hash/entry", sha(cls).equals(receipt.get("class_sha256"))
          && (OWNER + ".class").equals(receipt.get("emitted_class")));
    }
    return raw;
  }

  private static boolean absent(Path path) throws Exception {
    try {
      Files.readAttributes(path, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS);
      return false;
    } catch (NoSuchFileException missing) {
      return true;
    }
  }

  private static void dualSidecars(Fixture good) throws Exception {
    Path single = good.path().resolveSibling("Main.plan.json");
    Path target = good.path().resolveSibling("single-target.bin");
    byte[] sentinel = utf8("single sidecar target sentinel");
    for (String kind : List.of("file", "directory", "symlink", "dangling")) {
      if (kind.equals("file")) Files.write(single, sentinel);
      else if (kind.equals("directory")) Files.createDirectory(single);
      else {
        if (kind.equals("symlink")) Files.write(target, sentinel);
        Files.createSymbolicLink(single, target);
      }
      check("dual " + kind + " direct lstat refusal", refuses(() -> PlanCollectionBridge.requireSingleAbsent(good.path()), "cannot coexist"));
      boolean kept = switch (kind) {
        case "file" -> Arrays.equals(Files.readAllBytes(single), sentinel);
        case "directory" -> { try (var entries = Files.list(single)) { yield entries.findAny().isEmpty(); } }
        case "symlink" -> Files.readSymbolicLink(single).equals(target) && Arrays.equals(Files.readAllBytes(target), sentinel);
        case "dangling" -> Files.readSymbolicLink(single).equals(target) && absent(target);
        default -> throw new AssertionError(kind);
      };
      check("dual " + kind + " collection select refusal", refuses(() -> PlanCollectionBridge.select(good.path(), good.bytes()), "cannot coexist")
          && kept && Arrays.equals(Files.readAllBytes(good.path().resolveSibling("Main.plans.json")), good.wire()));
      Files.delete(single);
      if (kind.equals("symlink")) {
        if (!Arrays.equals(Files.readAllBytes(target), sentinel)) throw new IllegalStateException("owned target changed");
        Files.delete(target);
      }
    }
    PlanCollectionBridge.requireSingleAbsent(good.path());
    check("confirmed absence permits original pair after dual refusals", PlanCollectionBridge.select(good.path(), good.bytes()).members().size() == 2);
  }

  private static void mainRefusals(Path root, Fixture wrong) throws Exception {
    Path prior = root.resolve("prior.jar");
    Path fresh = root.resolve("fresh.jar");
    byte[] sentinel = utf8("owned prior output: retain every byte\n");
    Files.write(prior, sentinel);
    for (Path output : List.of(prior, fresh)) {
      ByteArrayOutputStream captured = new ByteArrayOutputStream();
      PrintStream previous = System.err;
      int status;
      try (PrintStream err = new PrintStream(captured, true, StandardCharsets.UTF_8)) {
        System.setErr(err);
        try {
          status = Main.run(new String[] {"--jar", output.toString(), wrong.path().toString()});
        } finally {
          System.setErr(previous);
        }
      }
      String diagnostic = captured.toString(StandardCharsets.UTF_8);
      boolean preserved = output.equals(prior) ? Arrays.equals(Files.readAllBytes(output), sentinel) : absent(output);
      check("real Main wrong-second refusal preserves " + output.getFileName(), status == 3
          && diagnostic.contains(WRONG_SECOND) && diagnostic.contains("rawSub") && preserved);
    }
  }

  private static void run(Path root) throws Exception {
    Fixture good = fixture(root, "good with spaces", true, "b1");
    Context context = admitted(good.doc());
    check("Reader provides exactly two closure bindings", good.doc().bindings().size() == 2 && context.verdicts().size() == 2);
    check("both real Admission verdicts admitted", context.verdicts().values().stream().allMatch(v -> v.refusal() == null));
    PlanCollectionBridge.Selected selected = PlanCollectionBridge.select(good.path(), good.bytes());
    check("full two-member selection", selected != null && selected.members().size() == 2);
    check("unchanged member bytes and numeric order", Arrays.equals(selected.members().get(0).planBytes(), utf8(good.first()))
        && Arrays.equals(selected.members().get(1).planBytes(), utf8(good.second()))
        && selected.members().get(0).plan().method().name().equals("b0") && selected.members().get(1).plan().method().name().equals("b1"));
    check("exact original collection wire", Arrays.equals(selected.collection().collectionBytes(), good.wire()));
    check("both selections bind ORIGINAL full DOC bytes/hash", selected.members().stream().allMatch(member ->
        Arrays.equals(member.docBytes(), good.bytes()) && member.docSha256().equals(member.plan().docSha256())
        && member.sourceSha256().equals(SOURCE)) && selected.members().get(0).docSha256().equals(sha(good.bytes())));
    Codegen cg = generator(context, selected);
    check("receipt before either replay refuses", refuses(() -> cg.planCollectionReceipt(new byte[0]), "consume both"));
    byte[] cls = cg.compile();
    check("actual emitted class magic", cls.length > 4 && cls[0] == (byte) 0xca && cls[1] == (byte) 0xfe && cls[2] == (byte) 0xba && cls[3] == (byte) 0xbe);
    // Resolve this generated class through the same loader used for execution.
    BytesLoader loader = new BytesLoader();
    Class<?> generated = loader.define(cls);
    var verificationErrors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.ofClassLoading(loader))).verify(cls);
    for (var error : verificationErrors) System.err.println("ClassFile verification: " + error);
    check("actual ClassFile verifier accepts", verificationErrors.isEmpty());
    check("no old single-plan receipt", cg.planReceipt(cls) == null);
    check("both selected methods emitted exactly once", methodCount(cls, "b0") == 1 && methodCount(cls, "b1") == 1);
    check("first actual plan arithmetic emitted once", opcodeCount(cls, "b0", Opcode.LADD) == 1);
    check("second actual plan arithmetic emitted once", opcodeCount(cls, "b1", Opcode.LSUB) == 1);
    check("methods retain distinct operations", opcodeCount(cls, "b0", Opcode.LSUB) == 0 && opcodeCount(cls, "b1", Opcode.LADD) == 0);
    Map<String, Object> link = Json.obj(Json.parse(utf8(cg.manifest(new ArrayList<>(context.verdicts().values())))), "actual link");
    List<Object> linked = Json.arr(link.get("bindings"), "link bindings");
    check("actual link contains both selected functions", linked.size() == 2);
    for (int i = 0; i < 2; i++) {
      Map<String, Object> row = Json.obj(linked.get(i), "function link");
      check("actual link complete ID/method/reps " + i, global(i == 0 ? "rawAdd" : "rawSub", 7 + i).equals(row.get("id"))
          && Integer.valueOf(i).equals(row.get("label")) && Integer.valueOf(2).equals(row.get("arity"))
          && "function".equals(row.get("kind")) && List.of("int", "int").equals(row.get("arg_reps"))
          && List.of("int").equals(row.get("result_reps")));
    }
    byte[] receipts = checkReceipts(cg, cls, good);
    runMethods(generated);

    Fixture wrong = fixture(root, "wrong second", true, "b9");
    PlanCollectionBridge.Selected badSelection = PlanCollectionBridge.select(wrong.path(), wrong.bytes());
    check("wrong SECOND label still passes shape/selection", badSelection.members().get(1).plan().method().name().equals("b9"));
    Codegen partial = generator(context, badSelection);
    check("wrong SECOND resolved target refuses whole compile", refuses(partial::compile, WRONG_SECOND));
    check("failed SECOND registration cannot issue receipt", refuses(() -> partial.planCollectionReceipt(cls), "consume both"));

    Map<String, Verdict> refused = new LinkedHashMap<>(context.verdicts());
    Verdict last = new ArrayList<>(refused.values()).get(1);
    refused.put(last.id().key(), new Verdict(last.id(), "test-owned prior refusal", last.refs()));
    Codegen preRefused = generator(new Context(context.admission(), context.doc(), refused), selected);
    check("already-refused SECOND cannot be silently omitted", refuses(preRefused::compile, "consume both"));
    check("already-refused SECOND cannot issue receipt", refuses(() -> preRefused.planCollectionReceipt(cls), "consume both"));

    Fixture missing = fixture(root, "missing second", false, "b1");
    check("bridge refuses missing SECOND worker independently", refuses(() -> PlanCollectionBridge.select(missing.path(), missing.bytes()), "no binding main:Main:rawSub:v"));
    Codegen absent = generator(admitted(missing.doc()), selected);
    check("Codegen independently refuses missing SECOND", refuses(absent::compile, "consume both"));
    check("missing SECOND cannot issue receipt", refuses(() -> absent.planCollectionReceipt(cls), "consume both"));

    Codegen retry = generator(admitted(good.doc()), selected);
    check("fresh retry cannot inherit partial consumption", refuses(() -> retry.planCollectionReceipt(cls), "consume both"));
    byte[] rebuilt = retry.compile();
    check("fresh retry emits actual class", rebuilt.length > 4 && rebuilt[0] == (byte) 0xca);
    check("fresh retry emits both methods once", methodCount(rebuilt, "b0") == 1 && methodCount(rebuilt, "b1") == 1);
    check("fresh retry same source produces same class", Arrays.equals(cls, rebuilt));
    check("fresh retry independently consumes both for receipt", Arrays.equals(receipts, retry.planCollectionReceipt(rebuilt)) && retry.planReceipt(rebuilt) == null);
    dualSidecars(good);
    mainRefusals(root, wrong);
    projectionChecks(root);
  }

  private static void removeOwned(Path root) throws Exception {
    try (var paths = Files.walk(root)) {
      for (Path path : paths.sorted(Comparator.reverseOrder()).toList()) Files.delete(path);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 1 || !Path.of(args[0]).isAbsolute()
        || !Files.isDirectory(Path.of(args[0]), LinkOption.NOFOLLOW_LINKS)) {
      throw new IllegalArgumentException("usage: PlanCollectionGlueCheck ABSOLUTE_OWNED_OUTPUT_PARENT");
    }
    Path owned = Files.createDirectory(Path.of(args[0]).resolve("plan-collection-glue-check"));
    try {
      run(owned);
    } finally {
      removeOwned(owned);
    }
    check("exclusive owned output removed", absent(owned));
    if (checks != DECLARED || failures != 0) {
      throw new AssertionError("PlanCollectionGlueCheck: " + failures + " failed; " + checks + " observed controls, expected " + DECLARED);
    }
    System.out.println("PlanCollectionGlueCheck: " + checks + " controls passed; 16 synthetic Fiber observations");
  }
}
