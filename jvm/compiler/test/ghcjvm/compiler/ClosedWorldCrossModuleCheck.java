// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.ImportBootstrap;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Json;
import ghcjvm.rts.LinkerCondyBootstrap;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.constantpool.DynamicConstantPoolEntry;
import java.lang.classfile.constantpool.InvokeDynamicEntry;
import java.lang.classfile.constantpool.MethodHandleEntry;
import java.lang.classfile.constantpool.PoolEntry;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Track C closed-world check: general link-closure-keyed cross-module
 * resolution (whole-program/closed-world link time, never benchmark
 * specific).
 *
 * <p>When the compiler runs with {@code -Dghcjvm.codegen.closedWorld=true}
 * and the compilation's admission carries a closed-world worker index for
 * the link closure it is compiling against, cross-module calls into the
 * closure emit a direct {@code invokestatic} to the callee's in-class
 * {@code b<N>$sdirect} forwarder (zero {@code imports[]} loads on the fast
 * path, no per-callsite {@code invokedynamic ImportBootstrap}), and settled
 * constructor/static descriptors whose defining module the closure owns load
 * via {@code LinkerCondyBootstrap} instead of the {@code cons[]}/{@code
 * statics[]} arrays. Targets outside the closure keep the established
 * fallback paths byte-identically (separate-compilation compatibility), and
 * the flag defaults off so every existing build is unchanged. Covers:
 *
 * <ol>
 *   <li>(a) the flag defaults off and toggles cleanly;</li>
 *   <li>(b) the in-memory manifest index round-trips (hit, miss, malformed
 *       input stays fail-soft) and attaches to the admission without
 *       mutating the shared base;</li>
 *   <li>(c) closed-world emission: static call plus condy constructor with
 *       zero {@code imports[]}/{@code cons[]} fast-path loads, versus the
 *       legacy emission with the flag off;</li>
 *   <li>(d) the absent-target fallback matches the legacy emission
 *       feature-for-feature (no static targets, {@code ImportBootstrap}
 *       kept, {@code Loader} still accepts);</li>
 *   <li>(e) link plus run parity: the static and legacy programs link and
 *       evaluate identically, so the constant-folded descriptors are the
 *       exact objects the array paths deliver.</li>
 * </ol>
 */
public final class ClosedWorldCrossModuleCheck {
  private ClosedWorldCrossModuleCheck() {}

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
    LinkerCondyBootstrap.resetForTest();
    try {
      flagDefaults();
    } catch (Throwable t) {
      check("closedworld: flag section ran", false, String.valueOf(t));
    }
    try {
      indexRoundTrip();
    } catch (Throwable t) {
      check("closedworld: index section ran", false, String.valueOf(t));
    }
    try {
      emissionFollowsClosure();
    } catch (Throwable t) {
      check("closedworld: emission section ran", false, String.valueOf(t));
    }
    try {
      fallbackMatchesLegacy();
    } catch (Throwable t) {
      check("closedworld: fallback section ran", false, String.valueOf(t));
    }
    try {
      linkRunParity();
    } catch (Throwable t) {
      check("closedworld: parity section ran", false, String.valueOf(t));
    }
    System.out.println(
        "closedworld-crossmodule-checks " + checks + " failures=" + FAILURES.size());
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

  // ------------------------------------------------------------ (a) flag

  private static String oldClosedWorld;

  private static void restoreClosedWorld() {
    if (oldClosedWorld == null) {
      System.clearProperty("ghcjvm.codegen.closedWorld");
    } else {
      System.setProperty("ghcjvm.codegen.closedWorld", oldClosedWorld);
    }
  }

  private static void flagDefaults() {
    oldClosedWorld = System.getProperty("ghcjvm.codegen.closedWorld");
    try {
      System.clearProperty("ghcjvm.codegen.closedWorld");
      check("closedworld: flag defaults off", !Codegen.closedWorldEnabled(), "on");
      System.setProperty("ghcjvm.codegen.closedWorld", "true");
      check("closedworld: flag toggles on", Codegen.closedWorldEnabled(), "off");
      System.setProperty("ghcjvm.codegen.closedWorld", "false");
      check("closedworld: flag toggles off", !Codegen.closedWorldEnabled(), "on");
    } finally {
      restoreClosedWorld();
    }
  }

  // ------------------------------------------------------------ (b) index

  private static void indexRoundTrip() throws Exception {
    Map<String, Codegen.CrossJarWorkers.Entry> empty =
        Codegen.CrossJarWorkers.indexOfManifests(null);
    check("closedworld: null index is empty", empty.isEmpty(), String.valueOf(empty));
    Map<String, byte[]> bad = Map.of("hs/u/Nope.link.json", new byte[] {0, 1, 2, 3});
    check("closedworld: malformed manifest is fail-soft",
        Codegen.CrossJarWorkers.indexOfManifests(bad).isEmpty(), "resolved");
    check("closedworld: empty index misses",
        Codegen.CrossJarWorkers.indexOfManifests(Map.of()).isEmpty(), "resolved");
    // Admission without an attached index covers its own modules but
    // resolves no static workers.
    Jstg.Doc callee = Reader.read(calleeBytes());
    Jstg.Doc caller = Reader.read(callerBytes());
    Admission bare = new Admission(Map.of(callee.module(), callee, caller.module(), caller));
    check("closedworld: bare admission misses worker",
        bare.closedWorker("u", "CWCal", "callee") == null, "resolved");
    check("closedworld: bare admission covers both modules",
        bare.covers("u", "CWCal") && bare.covers("u", "CWGo")
            && bare.covers(null, "CWCal") && !bare.covers("u", "CWNope")
            && !bare.covers(null, null),
        "membership wrong");
    Map<String, Codegen.CrossJarWorkers.Entry> idx = Map.of("u\0CWCal\0callee",
        new Codegen.CrossJarWorkers.Entry("hs/u/CWCal", 1, "b0$sdirect",
            "(Lghcjvm/rts/Fiber;J)I"));
    Admission attached = bare.withClosedWorld(idx);
    Codegen.CrossJarWorkers.Entry hit = attached.closedWorker("u", "CWCal", "callee");
    check("closedworld: attached admission hits worker",
        hit != null && hit.cls().equals("hs/u/CWCal") && hit.direct().equals("b0$sdirect"),
        String.valueOf(hit));
    check("closedworld: attached admission still misses unknown",
        attached.closedWorker("u", "CWCal", "nope") == null
            && attached.closedWorker("u", "CWNope", "callee") == null,
        "resolved");
    check("closedworld: base admission unmutated",
        bare.closedWorker("u", "CWCal", "callee") == null, "leaked");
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

  private static Map<String, Object> litInt(int value) {
    return m("e", "lit", "lit", numLit(Integer.toString(value)));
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

  private static Map<String, Object> conE(
      String unit, String module, String con, List<Object> args) {
    return m("e", "con", "con", ctorId(unit, module, con), "args", args,
        "arg_reps", List.of());
  }

  private static byte[] calleeBytes() {
    Object body = casePrim(
        opPrim("+#", List.of(varArg(lid("sc", 0)), m("lit", numLit("1"))), List.of("int")),
        "t", List.of("int"));
    Object entry = bindEntry(topBinder("u", "CWCal", "callee", List.of("int")),
        closureRhs(List.of(localBinder("sc", 0, List.of("int"))), body, List.of("int")));
    return docBytes("CWCal", List.of(bindItem(List.of(entry))), List.of(ctorDesc(
        "u", "CWCal", "D", 2, List.of("int"))), List.of(), List.of());
  }

  private static byte[] callerBytes() {
    Object call = casePrim(
        app(gid("u", "CWCal", "v", "callee"), List.of(varArg(lid("n", 0)))),
        "r", List.of("int"));
    Object goEntry = bindEntry(topBinder("u", "CWGo", "go", List.of("int")),
        closureRhs(List.of(localBinder("n", 0, List.of("int"))), call, List.of("int")));
    Object mkEntry = bindEntry(topBinder("u", "CWGo", "mkd", List.of("lifted")),
        closureRhs(List.of(localBinder("s", 0, List.of("int"))),
            conE("u", "CWCal", "D", List.of(varArg(lid("s", 0)))), List.of("lifted")));
    return docBytes("CWGo", List.of(bindItem(List.of(goEntry, mkEntry))),
        List.of(ctorDesc("u", "CWCal", "D", 2, List.of("int"))),
        List.of(external("u", "CWCal", "callee", 1, List.of("int"))),
        List.of(importOf("CWCal")));
  }

  private static byte[] docBytes(String module, List<Object> bindings,
      List<Object> ctors, List<Object> externals, List<Object> imports) {
    Map<String, Object> doc = m("bindings", bindings, "constructors", ctors,
        "externals", externals, "format", "jstg",
        "interface", m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", imports),
        "module", m("name", module, "unit", "u"),
        "opt", "-O1", "opt_flags", List.of(),
        "producer", m("frontend", "closedworld-check", "ghc", "9.14"),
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

  private static List<String> indyBootstrapOwners(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (PoolEntry e : ClassFile.of().parse(bytes).constantPool()) {
      if (e instanceof MethodHandleEntry mh) {
        out.add(mh.reference().owner().asInternalName() + "#" + mh.reference().name());
      }
    }
    return out;
  }

  private static long countFieldGets(byte[] bytes, String field) throws Exception {
    long n = 0;
    for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
      if (mm.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : mm.code().get().elementList()) {
        if (el instanceof FieldInstruction fi
            && fi.opcode() == Opcode.GETFIELD
            && fi.field().name().stringValue().equals(field)) {
          n++;
        }
      }
    }
    return n;
  }

  private static List<String> condyTypes(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (PoolEntry e : ClassFile.of().parse(bytes).constantPool()) {
      if (e instanceof DynamicConstantPoolEntry dyn && !(e instanceof InvokeDynamicEntry)) {
        out.add(dyn.nameAndType().type().stringValue());
      }
    }
    return out;
  }

  // ------------------------------------------------------------ compiles

  private record CallerBuilds(Map<String, byte[]> legacy, Map<String, byte[]> closed,
      Map<String, byte[]> callee) {}

  private static CallerBuilds compileBoth() throws Exception {
    Jstg.Doc callee = Reader.read(calleeBytes());
    Jstg.Doc caller = Reader.read(callerBytes());
    Admission base = new Admission(Map.of(callee.module(), callee, caller.module(), caller));
    Map<String, byte[]> calleeFiles = Main.compileModule(base, callee, null, null, null,
        null, null, null);
    byte[] manifest = null;
    for (Map.Entry<String, byte[]> e : calleeFiles.entrySet()) {
      if (e.getKey().endsWith(".link.json")) {
        manifest = e.getValue();
      }
    }
    if (manifest == null) {
      throw new IllegalStateException("callee manifest missing: " + calleeFiles.keySet());
    }
    Map<String, Codegen.CrossJarWorkers.Entry> idx =
        Codegen.CrossJarWorkers.indexOfManifests(Map.of("hs/u/CWCal.link.json", manifest));
    oldClosedWorld = System.getProperty("ghcjvm.codegen.closedWorld");
    Map<String, byte[]> legacy;
    try {
      System.setProperty("ghcjvm.codegen.closedWorld", "false");
      legacy = Main.compileModule(base, caller, null, null, null, null, null, null);
    } finally {
      restoreClosedWorld();
    }
    Map<String, byte[]> closed;
    try {
      System.setProperty("ghcjvm.codegen.closedWorld", "true");
      closed =
          Main.compileModule(base.withClosedWorld(idx), caller, null, null, null, null, null,
              null);
    } finally {
      restoreClosedWorld();
    }
    return new CallerBuilds(legacy, closed, calleeFiles);
  }

  // ------------------------------------------------------------ (c) emission

  private static void emissionFollowsClosure() throws Exception {
    CallerBuilds builds = compileBoth();
    byte[] legacyCaller = builds.legacy().get("hs/u/CWGo.class");
    byte[] closedCaller = builds.closed().get("hs/u/CWGo.class");
    if (legacyCaller == null || closedCaller == null) {
      throw new IllegalStateException(
          "caller class missing: " + builds.legacy().keySet() + " / "
              + builds.closed().keySet());
    }
    check("closedworld: legacy caller keeps ImportBootstrap",
        indyBootstrapOwners(legacyCaller).contains("ghcjvm/rts/ImportBootstrap#bootstrap"),
        String.valueOf(indyBootstrapOwners(legacyCaller)));
    check("closedworld: legacy caller has no static direct",
        staticDirectTargets(legacyCaller).isEmpty(),
        String.valueOf(staticDirectTargets(legacyCaller)));
    check("closedworld: legacy caller bulk array-backed",
        !condyTypes(legacyCaller).contains("Lghcjvm/rts/Info;")
            && !condyTypes(legacyCaller).contains("Lghcjvm/rts/Con;"),
        String.valueOf(condyTypes(legacyCaller)));
    check("closedworld: legacy caller loads tables",
        countFieldGets(legacyCaller, "imports") >= 1
            && countFieldGets(legacyCaller, "cons") >= 1,
        "imports/cons loads missing");
    List<String> targets = staticDirectTargets(closedCaller);
    check("closedworld: closed caller links sdirect statically",
        targets.size() == 1 && targets.get(0).startsWith("hs/u/CWCal.b")
            && targets.get(0).endsWith("$sdirect"),
        String.valueOf(targets));
    check("closedworld: closed caller needs no ImportBootstrap",
        indyBootstrapOwners(closedCaller).stream()
            .noneMatch(s -> s.startsWith("ghcjvm/rts/ImportBootstrap")),
        String.valueOf(indyBootstrapOwners(closedCaller)));
    check("closedworld: closed caller resolves condy",
        condyTypes(closedCaller).contains("Lghcjvm/rts/Info;"),
        String.valueOf(condyTypes(closedCaller)));
    check("closedworld: closed caller elides table loads",
        countFieldGets(closedCaller, "imports") >= 1
            && countFieldGets(closedCaller, "cons") == 0,
        "imports=" + countFieldGets(closedCaller, "imports") + " cons="
            + countFieldGets(closedCaller, "cons"));
    new Loader(classesOnly(builds.callee())).verify("hs/u/CWCal", "hs/u/CWCal");
    check("closedworld: callee passes loader", true, "");
    new Loader(classesOnly(builds.closed())).verify("hs/u/CWGo", "hs/u/CWGo");
    check("closedworld: closed caller passes loader", true, "");
    new Loader(classesOnly(builds.legacy())).verify("hs/u/CWGo", "hs/u/CWGo");
    check("closedworld: legacy caller passes loader", true, "");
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

  // ------------------------------------------------------------ (d) fallback

  private static void fallbackMatchesLegacy() throws Exception {
    Jstg.Doc caller = Reader.read(callerBytes());
    Jstg.Doc callee = Reader.read(calleeBytes());
    Admission base = new Admission(Map.of(callee.module(), callee, caller.module(), caller));
    oldClosedWorld = System.getProperty("ghcjvm.codegen.closedWorld");
    Map<String, byte[]> off;
    Map<String, byte[]> onNoIndex;
    try {
      System.setProperty("ghcjvm.codegen.closedWorld", "false");
      off = Main.compileModule(base, caller, null, null, null, null, null, null);
    } finally {
      restoreClosedWorld();
    }
    try {
      System.setProperty("ghcjvm.codegen.closedWorld", "true");
      onNoIndex = Main.compileModule(base, caller, null, null, null, null, null, null);
    } finally {
      restoreClosedWorld();
    }
    byte[] offBytes = off.get("hs/u/CWGo.class");
    byte[] onBytes = onNoIndex.get("hs/u/CWGo.class");
    if (offBytes == null || onBytes == null) {
      throw new IllegalStateException("caller class missing");
    }
    // No index attached: the armed flag with an absent static target emits
    // exactly the legacy call shape (separate-compilation compatibility),
    // while the constructor still resolves via condy: the defining module
    // is admitted, so it is in the closure even though no worker index was
    // attached (membership-driven, index-independent).
    check("closedworld: absent target keeps ImportBootstrap",
        indyBootstrapOwners(onBytes).contains("ghcjvm/rts/ImportBootstrap#bootstrap"),
        String.valueOf(indyBootstrapOwners(onBytes)));
    check("closedworld: absent target has no static direct",
        staticDirectTargets(onBytes).isEmpty(), String.valueOf(staticDirectTargets(onBytes)));
    check("closedworld: absent target loads imports table",
        countFieldGets(onBytes, "imports") >= 1, "imports loads missing");
    check("closedworld: absent target constructor still resolves condy",
        condyTypes(onBytes).contains("Lghcjvm/rts/Info;"),
        String.valueOf(condyTypes(onBytes)));
    new Loader(classesOnly(onNoIndex)).verify("hs/u/CWGo", "hs/u/CWGo");
    check("closedworld: fallback passes loader", true, "");
    genuinelyAbsent();
  }

  /**
   * The defining module is not admitted at all: the armed flag must not
   * emit a condy for it (which would fail at runtime instead of refusing
   * cleanly). The compile either refuses the unknown reference up front
   * or emits the legacy array shape; either way no {@code Info}/{@code Con}
   * condy may name the absent module's descriptor.
   */
  private static void genuinelyAbsent() throws Exception {
    Jstg.Doc caller = Reader.read(callerBytes());
    Admission alone = new Admission(Map.of(caller.module(), caller));
    oldClosedWorld = System.getProperty("ghcjvm.codegen.closedWorld");
    Map<String, byte[]> files;
    boolean refused = false;
    String refusal = "";
    try {
      System.setProperty("ghcjvm.codegen.closedWorld", "true");
      try {
        files = Main.compileModule(alone, caller, null, null, null, null, null, null);
      } catch (Admission.Inconsistent | Json.Refused | Codegen.Failure e) {
        refused = true;
        refusal = String.valueOf(e.getMessage());
        files = null;
      }
    } finally {
      restoreClosedWorld();
    }
    if (refused) {
      check("closedworld: unadmitted module refuses at compile time", true, "");
      return;
    }
    byte[] bytes = files.get("hs/u/CWGo.class");
    if (bytes == null) {
      throw new IllegalStateException("caller class missing");
    }
    // The reference is refused at admission, so the call site compiles to a
    // fault block (no call emitted at all): the load-bearing properties are
    // no static targets and no Info/Con condy for the absent module.
    check("closedworld: unadmitted module keeps legacy emission",
        staticDirectTargets(bytes).isEmpty()
            && !condyTypes(bytes).contains("Lghcjvm/rts/Info;")
            && !condyTypes(bytes).contains("Lghcjvm/rts/Con;"),
        "static=" + staticDirectTargets(bytes) + " condy=" + condyTypes(bytes));
    new Loader(classesOnly(files)).verify("hs/u/CWGo", "hs/u/CWGo");
    check("closedworld: unadmitted fallback passes loader", true, "");
  }

  // ------------------------------------------------------------ (e) parity

  private static Map<String, byte[]> merged(CallerBuilds builds, boolean closed) {
    Map<String, byte[]> out = new LinkedHashMap<>(builds.callee());
    out.putAll(closed ? builds.closed() : builds.legacy());
    return out;
  }

  private static long runGo(Map<String, byte[]> files, long input, String flavor)
      throws Exception {
    Info entry;
    try {
      entry = new Linker(files).link("CWGo", "go", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused e) {
      throw new IllegalStateException(flavor + " go link refused: " + e.getMessage(), e);
    }
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = input;
    f.next = entry;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(flavor + " go status=" + status);
    }
    return f.w[0];
  }

  private static Con runMkd(Map<String, byte[]> files, long input, String flavor)
      throws Exception {
    Info entry;
    try {
      entry =
          new Linker(files).link("CWGo", "mkd", 1, List.of("int"), List.of("lifted"));
    } catch (Linker.Refused e) {
      throw new IllegalStateException(flavor + " mkd link refused: " + e.getMessage(), e);
    }
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.w[0] = input;
    f.next = entry;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          flavor + " mkd status=" + status + " fault=" + f.faultMessage());
    }
    if (!(f.r[0] instanceof Con got)) {
      throw new IllegalStateException(flavor + " mkd not a Con: " + f.r[0]);
    }
    return got;
  }

  private static void checkMkd(Con got, String flavor) {
    check("closedworld: " + flavor + " mkd builds D",
        got.tag() == 2 && got.wordCount() == 1 && got.word(0) == 41L,
        "tag=" + got.tag() + " words=" + got.wordCount());
  }

  private static void linkRunParity() throws Exception {
    CallerBuilds builds = compileBoth();
    LinkerCondyBootstrap.resetForTest();
    ImportBootstrap.resetForTests();
    long legacyGo = runGo(merged(builds, false), 41L, "legacy");
    Con legacyCon = runMkd(merged(builds, false), 41L, "legacy");
    LinkerCondyBootstrap.resetForTest();
    ImportBootstrap.resetForTests();
    long closedGo = runGo(merged(builds, true), 41L, "static");
    Con closedCon = runMkd(merged(builds, true), 41L, "static");
    check("closedworld: legacy go runs", legacyGo == 42L, "w0=" + legacyGo);
    check("closedworld: static go runs", closedGo == 42L, "w0=" + closedGo);
    check("closedworld: go parity", legacyGo == closedGo,
        "legacy=" + legacyGo + " closed=" + closedGo);
    checkMkd(legacyCon, "legacy");
    checkMkd(closedCon, "static");
  }
}
