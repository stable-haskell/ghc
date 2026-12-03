// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.ImportBootstrap;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.constantpool.MethodHandleEntry;
import java.lang.classfile.constantpool.PoolEntry;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Pruned link-lane stored-index check: an in-program callee must never
 * resolve through the pre-pruning {@code --cp} worker index (see Note
 * [Emitted-here callees skip the stored static index] in Codegen).
 *
 * <p>The stored index ({@code boot-links-stored.jar}) carries full-build
 * {@code b<N>} labels while the link lane emits only the reachable
 * closure with renumbered blocks, so a stored-index hit names a
 * {@code b<N>$sdirect} forwarder the freshly emitted callee class does
 * not define. The mismatch is verifier-silent and faults at run time
 * with {@code NoSuchMethodError} (observed: {@code Real.b167} on T7689
 * at {@code -O1}, {@code Bignum.Integer.b91} on single-use
 * {@code Ratio} at {@code -O0}). Covers:
 *
 * <ol>
 *   <li>(regression) with the callee module emitted here, a poisoned
 *       stored entry ({@code b999$sdirect}) is skipped: no static
 *       target, {@code ImportBootstrap} kept, loader accepts, and the
 *       linked program runs the real callee to the exact oracle
 *       value;</li>
 *   <li>(positive) without an emitted-module set (out-of-program
 *       callee: bound-archive reuse, genuine separate compilation) the
 *       same stored entry still resolves to the static fast path, and
 *       the admission predicate reports exactly the attached set;</li>
 *   <li>(negative) descriptor mismatch, non-{@code hs/} owner, and
 *       empty index all stay symbolic under the emitted-here
 *       admission.</li>
 * </ol>
 */
public final class PrunedLinkLaneStoredIndexCheck {
  private PrunedLinkLaneStoredIndexCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    ImportBootstrap.resetForTests();
    try {
      emittedHereSkipsPoisonedIndex();
    } catch (Throwable t) {
      check("prunedindex: regression section ran", false, String.valueOf(t));
    }
    try {
      bareAdmissionKeepsStoredIndex();
    } catch (Throwable t) {
      check("prunedindex: positive section ran", false, String.valueOf(t));
    }
    try {
      mismatchesStaySymbolic();
    } catch (Throwable t) {
      check("prunedindex: negative section ran", false, String.valueOf(t));
    }
    try {
      emittedSetSemantics();
    } catch (Throwable t) {
      check("prunedindex: predicate section ran", false, String.valueOf(t));
    }
    System.out.println(
        "prunedlinklane-storedindex-checks " + checks + " failures=" + FAILURES.size());
    for (String f : FAILURES) {
      System.out.println("FAILURE " + f);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ documents

  private static Map<String, Object> m(Object... kv) {
    Map<String, Object> out = new LinkedHashMap<>();
    for (int i = 0; i < kv.length; i += 2) {
      out.put((String) kv[i], kv[i + 1]);
    }
    return out;
  }

  private static Map<String, Object> gid(String unit, String module, String ns, String name) {
    return m("entity", "binding", "module", module, "name", name, "ns", ns, "unit", unit);
  }

  private static Map<String, Object> ctorId(String unit, String module, String name) {
    return m("entity", "constructor", "module", module, "name", name, "ns", "d",
        "unit", unit);
  }

  private static Map<String, Object> lid(String name, int ord) {
    return m("entity", "binding", "name", name, "ns", "v", "ord", ord);
  }

  private static Map<String, Object> topBinder(
      String unit, String module, String name, List<String> reps) {
    return m("exported", true, "id", gid(unit, module, "v", name), "reps", reps);
  }

  private static Map<String, Object> localBinder(String name, int ord, List<String> reps) {
    return m("id", lid(name, ord), "reps", reps);
  }

  private static Map<String, Object> closureRhs(
      List<Object> args, Object body, List<String> typeReps) {
    return m("args", args, "body", body, "ccs", "dont-care", "free", List.of(),
        "kind", "closure", "type_reps", typeReps, "update", "reentrant");
  }

  private static Map<String, Object> bindItem(List<Object> binds) {
    return m("binds", binds, "kind", "bind", "rec", false);
  }

  private static Map<String, Object> bindEntry(Map<String, Object> binder, Object rhs) {
    Map<String, Object> e = new LinkedHashMap<>();
    e.put("binder", binder);
    e.put("rhs", rhs);
    return e;
  }

  private static Map<String, Object> app(Object fun, List<Object> args) {
    return m("args", args, "e", "app", "fun", fun);
  }

  private static Map<String, Object> varArg(Map<String, Object> id) {
    return m("var", id);
  }

  private static Map<String, Object> opPrim(String name, List<Object> args, List<String> reps) {
    return m("args", args, "e", "op", "op", m("k", "primop", "name", name),
        "result_reps", reps);
  }

  private static Map<String, Object> casePrim(
      Object scrut, String binderName, List<String> binderReps) {
    return m("alt_type", m("rep", "int", "t", "prim"), "alts",
        List.of(m("binders", List.of(), "con", m("c", "default"), "rhs",
            app(lid(binderName, 0), List.of()))),
        "binder", localBinder(binderName, 0, binderReps), "e", "case", "scrut", scrut);
  }

  private static Map<String, Object> numLit(String value) {
    return m("l", "number", "type", "int", "value", value);
  }

  private static Map<String, Object> external(
      String unit, String module, String name, int arity, List<String> reps) {
    return m("arity", arity, "details", "other", "id", gid(unit, module, "v", name),
        "lf", "function", "reps", reps);
  }

  private static Map<String, Object> importOf(String module) {
    return m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "module", module);
  }

  private static Map<String, Object> ctorDesc(
      String unit, String module, String name, int tag, List<String> fields) {
    Map<String, Object> d = new LinkedHashMap<>();
    d.put("id", ctorId(unit, module, name));
    d.put("tycon", gid(unit, module, "T", "t"));
    d.put("tag", tag);
    d.put("rep_arity", fields.size());
    d.put("field_reps", fields);
    return d;
  }

  private static byte[] calleeBytes() {
    Object body = casePrim(
        opPrim("+#", List.of(varArg(lid("sc", 0)), m("lit", numLit("1"))), List.of("int")),
        "t", List.of("int"));
    Object entry = bindEntry(topBinder("u", "PLCal", "callee", List.of("int")),
        closureRhs(List.of(localBinder("sc", 0, List.of("int"))), body, List.of("int")));
    return docBytes("PLCal", List.of(bindItem(List.of(entry))), List.of(ctorDesc(
        "u", "PLCal", "D", 2, List.of("int"))), List.of(), List.of());
  }

  private static byte[] callerBytes() {
    Object call = casePrim(
        app(gid("u", "PLCal", "v", "callee"), List.of(varArg(lid("n", 0)))),
        "r", List.of("int"));
    Object goEntry = bindEntry(topBinder("u", "PLGo", "go", List.of("int")),
        closureRhs(List.of(localBinder("n", 0, List.of("int"))), call, List.of("int")));
    return docBytes("PLGo", List.of(bindItem(List.of(goEntry))),
        List.of(ctorDesc("u", "PLCal", "D", 2, List.of("int"))),
        List.of(external("u", "PLCal", "callee", 1, List.of("int"))),
        List.of(importOf("PLCal")));
  }

  private static byte[] docBytes(String module, List<Object> bindings,
      List<Object> ctors, List<Object> externals, List<Object> imports) {
    Map<String, Object> doc = m("bindings", bindings, "constructors", ctors,
        "externals", externals, "format", "jstg",
        "interface", m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", imports),
        "module", m("name", module, "unit", "u"),
        "opt", "-O1", "opt_flags", List.of(),
        "producer", m("frontend", "prunedindex-check", "ghc", "9.14"),
        "profile", m("jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64",
            "profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "word_bits", 64),
        "requires", List.of(), "tycons", List.of(), "version", "2.0-draft");
    return ghcjvm.rts.Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  // ------------------------------------------------------------ scanners

  private static List<String> staticDirectTargets(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
      if (mm.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : mm.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().owner().asInternalName().startsWith("hs/")
            && inv.method().name().stringValue().matches("b\\d+\\$sdirect")) {
          out.add(inv.method().owner().asInternalName() + "."
              + inv.method().name().stringValue());
        }
      }
    }
    return out;
  }

  private static boolean keepsImportBootstrap(byte[] bytes) throws Exception {
    for (PoolEntry e : ClassFile.of().parse(bytes).constantPool()) {
      if (e instanceof MethodHandleEntry mh
          && mh.reference().owner().asInternalName()
              .equals("ghcjvm/rts/ImportBootstrap")) {
        return true;
      }
    }
    return false;
  }

  private static Map<String, byte[]> classesOnly(Map<String, byte[]> files) {
    Map<String, byte[]> classes = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        classes.put(e.getKey().substring(0, e.getKey().length() - ".class".length()),
            e.getValue());
      }
    }
    return classes;
  }

  // ------------------------------------------------------------ fixtures

  private static final String POISON_DIRECT = "b999$sdirect";
  private static final String POISON_DESC = "(Lghcjvm/rts/Fiber;J)I";

  private static Map<String, Codegen.CrossJarWorkers.Entry> poisonIndex() {
    return Map.of("u\0PLCal\0callee",
        new Codegen.CrossJarWorkers.Entry("hs/u/PLCal", 1, POISON_DIRECT, POISON_DESC));
  }

  private static Jstg.Doc[] program() throws Exception {
    return new Jstg.Doc[] {Reader.read(calleeBytes()), Reader.read(callerBytes())};
  }

  private static byte[] callerClass(Map<String, byte[]> files) {
    byte[] bytes = files.get("hs/u/PLGo.class");
    if (bytes == null) {
      throw new IllegalStateException("caller class missing: " + files.keySet());
    }
    return bytes;
  }

  private static Map<String, byte[]> compileCaller(Admission admission, Jstg.Doc caller)
      throws Exception {
    return Main.compileModule(admission, caller, null, null, null, null, null, null);
  }

  // ------------------------------------------------------------ regression

  private static void emittedHereSkipsPoisonedIndex() throws Exception {
    Jstg.Doc[] docs = program();
    Admission admission = new Admission(Map.of(docs[0].module(), docs[0], docs[1].module(),
        docs[1])).withEmittedModules(Set.of("PLCal", "PLGo"));
    Codegen.CrossJarWorkers.setActive(poisonIndex());
    Map<String, byte[]> calleeFiles;
    Map<String, byte[]> callerFiles;
    try {
      calleeFiles = Main.compileModule(admission, docs[0], null, null, null, null, null,
          null);
      callerFiles = compileCaller(admission, docs[1]);
    } finally {
      Codegen.CrossJarWorkers.setActive(Map.of());
    }
    List<String> targets = staticDirectTargets(callerClass(callerFiles));
    check("prunedindex: emitted-here caller skips the poisoned forwarder",
        targets.isEmpty(), String.valueOf(targets));
    check("prunedindex: emitted-here caller keeps ImportBootstrap",
        keepsImportBootstrap(callerClass(callerFiles)), "bootstrap missing");
    try {
      new Loader(classesOnly(callerFiles)).verify("hs/u/PLGo", "hs/u/PLGo");
      check("prunedindex: emitted-here caller passes loader", true, "");
    } catch (Loader.Rejected rej) {
      check("prunedindex: emitted-here caller passes loader", false, String.valueOf(rej));
    }
    Map<String, byte[]> linked = new LinkedHashMap<>(calleeFiles);
    linked.putAll(callerFiles);
    Info entry;
    try {
      entry = new Linker(linked).link("PLGo", "go", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused e) {
      check("prunedindex: symbolic caller links by name", false, String.valueOf(e));
      return;
    }
    check("prunedindex: symbolic caller links by name", true, "");
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 41L;
    f.next = entry;
    int status = Dispatcher.run(f);
    check("prunedindex: linked go runs to DONE", status == Abi.DONE,
        "status=" + status + " fault=" + f.faultMessage());
    check("prunedindex: go(41) is the exact oracle 42", f.w[0] == 42L, "w0=" + f.w[0]);
  }

  // ------------------------------------------------------------ positive

  private static void bareAdmissionKeepsStoredIndex() throws Exception {
    Jstg.Doc[] docs = program();
    Admission bare = new Admission(Map.of(docs[0].module(), docs[0], docs[1].module(),
        docs[1]));
    Codegen.CrossJarWorkers.setActive(poisonIndex());
    Map<String, byte[]> callerFiles;
    try {
      callerFiles = compileCaller(bare, docs[1]);
    } finally {
      Codegen.CrossJarWorkers.setActive(Map.of());
    }
    List<String> targets = staticDirectTargets(callerClass(callerFiles));
    check("prunedindex: out-of-program callee keeps the stored fast path",
        targets.size() == 1 && targets.get(0).equals("hs/u/PLCal." + POISON_DIRECT),
        String.valueOf(targets));
    try {
      new Loader(classesOnly(callerFiles)).verify("hs/u/PLGo", "hs/u/PLGo");
      check("prunedindex: static caller passes loader", true, "");
    } catch (Loader.Rejected rej) {
      check("prunedindex: static caller passes loader", false, String.valueOf(rej));
    }
  }

  // ------------------------------------------------------------ negative

  private static Map<String, byte[]> compileWithIndex(Admission admission, Jstg.Doc caller,
      Map<String, Codegen.CrossJarWorkers.Entry> index) throws Exception {
    Codegen.CrossJarWorkers.setActive(index);
    try {
      return compileCaller(admission, caller);
    } finally {
      Codegen.CrossJarWorkers.setActive(Map.of());
    }
  }

  private static void mismatchesStaySymbolic() throws Exception {
    Jstg.Doc[] docs = program();
    Admission admission = new Admission(Map.of(docs[0].module(), docs[0], docs[1].module(),
        docs[1])).withEmittedModules(Set.of("PLCal", "PLGo"));
    Map<String, Codegen.CrossJarWorkers.Entry> wrongDesc = Map.of("u\0PLCal\0callee",
        new Codegen.CrossJarWorkers.Entry("hs/u/PLCal", 1, POISON_DIRECT,
            "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Fiber;)I"));
    Map<String, byte[]> wrongFiles = compileWithIndex(admission, docs[1], wrongDesc);
    check("prunedindex: descriptor drift stays symbolic",
        staticDirectTargets(callerClass(wrongFiles)).isEmpty()
            && keepsImportBootstrap(callerClass(wrongFiles)),
        "drift resolved");
    Map<String, Codegen.CrossJarWorkers.Entry> wrongOwner = Map.of("u\0PLCal\0callee",
        new Codegen.CrossJarWorkers.Entry("other/PLCal", 1, POISON_DIRECT, POISON_DESC));
    Map<String, byte[]> ownerFiles = compileWithIndex(admission, docs[1], wrongOwner);
    check("prunedindex: non-hs owner stays symbolic",
        staticDirectTargets(callerClass(ownerFiles)).isEmpty()
            && keepsImportBootstrap(callerClass(ownerFiles)),
        "foreign owner resolved");
    Map<String, byte[]> emptyFiles = compileWithIndex(admission, docs[1], Map.of());
    check("prunedindex: empty index stays symbolic",
        staticDirectTargets(callerClass(emptyFiles)).isEmpty()
            && keepsImportBootstrap(callerClass(emptyFiles)),
        "empty index resolved");
  }

  // ------------------------------------------------------------ predicate

  private static void emittedSetSemantics() throws Exception {
    Jstg.Doc[] docs = program();
    Admission bare = new Admission(Map.of(docs[0].module(), docs[0], docs[1].module(),
        docs[1]));
    check("prunedindex: bare admission emits nothing here",
        !bare.isEmitted("PLCal") && !bare.isEmitted("PLGo"), "covered");
    check("prunedindex: null module is never emitted here", !bare.isEmitted(null),
        "covered");
    Admission attached = bare.withEmittedModules(Set.of("PLCal", "PLGo"));
    check("prunedindex: attached set reports exactly its members",
        attached.isEmitted("PLCal") && attached.isEmitted("PLGo")
            && !attached.isEmitted("PLNope") && !attached.isEmitted(null),
        "membership wrong");
    check("prunedindex: base admission unmutated",
        !bare.isEmitted("PLCal") && !bare.isEmitted("PLGo"), "leaked");
    Admission nullAttached = bare.withEmittedModules(null);
    check("prunedindex: null set keeps legacy behavior",
        !nullAttached.isEmitted("PLCal"), "resolved");
    Admission closed = attached.withClosedWorld(Map.of("u\0PLCal\0callee",
        new Codegen.CrossJarWorkers.Entry("hs/u/PLCal", 1, "b0$sdirect", POISON_DESC)));
    check("prunedindex: closed-world attach preserves the emitted set",
        closed.isEmitted("PLCal") && closed.isEmitted("PLGo")
            && closed.closedWorker("u", "PLCal", "callee") != null,
        "set lost");
  }
}
