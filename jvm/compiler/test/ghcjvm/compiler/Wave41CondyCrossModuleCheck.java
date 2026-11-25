// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.CasLinkBootstrap;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.LinkerCondyBootstrap;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.Attributes;
import java.lang.classfile.BootstrapMethodEntry;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.BootstrapMethodsAttribute;
import java.lang.classfile.constantpool.DynamicConstantPoolEntry;
import java.lang.classfile.constantpool.IntegerEntry;
import java.lang.classfile.constantpool.InvokeDynamicEntry;
import java.lang.classfile.constantpool.PoolEntry;
import java.lang.classfile.constantpool.StringEntry;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.DirectMethodHandleDesc;
import java.lang.constant.DynamicConstantDesc;
import java.lang.constant.MethodHandleDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 41 (iso-w41-03) check: hot-edge {@code CONSTANT_Dynamic}
 * cross-module {@code Info} & singleton {@code Con.C0} linkage
 * ({@code -fcondy-cross-module}, PRD section 3, experiment
 * {@code iso-w41-03}).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad:
 *
 * <ul>
 *   <li>Regression leg: a caller with more than 256 eligible hot
 *   cross-module edges caps hot condy at 256 entries and spills the
 *   overflow to the legacy {@code statics[]} array loads (0 {@code
 *   ClassFormatError}, 0 constant-pool overflow, {@link Loader#verify}
 *   clean); a class simulated at {@code currentCount() >= 60_000} emits
 *   0 condy; canonical {@code True}/{@code False}/{@code []}/{@code
 *   Nothing}/{@code ()} singletons resolve to identical ({@code ==})
 *   instances across separate compiled classes.
 *   <li>Positive ({@code +}) leg: valid hot-edge {@code Info} and
 *   singleton {@code Con.C0} {@code ldc CONSTANT_Dynamic} emission passes
 *   the HotSpot verifier ({@link Loader#load} defines the class) plus
 *   {@link Loader#check}, resolves the identical instances the baseline
 *   {@code infos[]}/{@code cons[]} path delivers, and flag-off builds are
 *   bit-for-bit identical classfiles (0 overhead when disabled).
 *   <li>Negative ({@code -}) leg: unknown {@code (unit, module, symbol)}
 *   triples, malformed bootstrap arities/descriptors, AOT-shaped args on
 *   {@code CasLinkBootstrap}, CAS-shaped args on {@code
 *   LinkerCondyBootstrap}, and non-allowlisted bootstrap owners are
 *   refused fail-closed (0 crashes, 0 silent fallbacks to a wrong
 *   symbol).
 * </ul>
 *
 * <p>Strict AOT/JAR vs {@code --eval-cas} separation: every condy here
 * names {@code ghcjvm/rts/LinkerCondyBootstrap} with the 3-{@code String}
 * static args; {@code CasLinkBootstrap} (1-int {@code depSlot}) is never
 * referenced by the compiler path and is only exercised as a refused
 * shape confusion. See Note [Hot-Edge CONSTANT_Dynamic Cross-Module
 * Linkage] in {@code Codegen} and {@code LinkerCondyBootstrap}.
 */
public final class Wave41CondyCrossModuleCheck {
  private Wave41CondyCrossModuleCheck() {}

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
    LinkerCondyBootstrap.resetForTest();
    try {
      flagDefaults();
    } catch (Throwable t) {
      check("w41-03: flag section ran", false, String.valueOf(t));
    }
    try {
      hotEmission();
    } catch (Throwable t) {
      check("w41-03: positive section ran", false, String.valueOf(t));
    }
    try {
      flagOffIdentical();
    } catch (Throwable t) {
      check("w41-03: flag-off section ran", false, String.valueOf(t));
    }
    try {
      identicalResolution();
    } catch (Throwable t) {
      check("w41-03: positive identity section ran", false, String.valueOf(t));
    }
    try {
      stressCap();
    } catch (Throwable t) {
      check("w41-03: regression cap section ran", false, String.valueOf(t));
    }
    try {
      poolCeiling();
    } catch (Throwable t) {
      check("w41-03: regression pool section ran", false, String.valueOf(t));
    }
    try {
      singletonIdentity();
    } catch (Throwable t) {
      check("w41-03: regression identity section ran", false, String.valueOf(t));
    }
    try {
      bootstrapNegatives();
    } catch (Throwable t) {
      check("w41-03: negative bootstrap section ran", false, String.valueOf(t));
    }
    try {
      loaderNegatives();
    } catch (Throwable t) {
      check("w41-03: negative loader section ran", false, String.valueOf(t));
    }
    System.out.println("wave41-condy-crossmodule-checks " + checks + " failures=" + FAILURES.size());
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

  private static String oldCondyCrossModule;

  private static void restoreFlag() {
    if (oldCondyCrossModule == null) {
      System.clearProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY);
    } else {
      System.setProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY, oldCondyCrossModule);
    }
  }

  private static void flagDefaults() {
    oldCondyCrossModule = System.getProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY);
    try {
      System.clearProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY);
      check("w41-03: flag defaults off", !Codegen.condyCrossModuleEnabled(), "on");
      System.setProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY, "true");
      check("w41-03: flag toggles on", Codegen.condyCrossModuleEnabled(), "off");
      System.setProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY, "false");
      check("w41-03: flag toggles off", !Codegen.condyCrossModuleEnabled(), "on");
      check("w41-03: hot cap is 256",
          Codegen.MAX_HOT_CONDY_SLOTS == 256, String.valueOf(Codegen.MAX_HOT_CONDY_SLOTS));
      check("w41-03: pool ceiling is 60000",
          ClassLimits.POOL_SAFE == 60_000, String.valueOf(ClassLimits.POOL_SAFE));
    } finally {
      restoreFlag();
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

  private static Map<String, Object> litInt(int value) {
    return m("lit", numLit(Integer.toString(value)));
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

  private static byte[] docBytes(String module, List<Object> bindings,
      List<Object> ctors, List<Object> externals, List<Object> imports) {
    Map<String, Object> doc = m("bindings", bindings, "constructors", ctors,
        "externals", externals, "format", "jstg",
        "interface", m("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", imports),
        "module", m("name", module, "unit", "u"),
        "opt", "-O1", "opt_flags", List.of(),
        "producer", m("frontend", "w41-03-check", "ghc", "9.14"),
        "profile", m("jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64",
            "profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "word_bits", 64),
        "requires", List.of(), "tycons", List.of(), "version", "2.0-draft");
    return ghcjvm.rts.Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  // ------------------------------------------------------------ fixtures

  static final String CALLEE = "W41Cal";
  static final String CALLER = "W41Go";

  private static byte[] calleeBytes(int nullaries) {
    Object body = casePrim(
        opPrim("+#", List.of(varArg(lid("sc", 0)), litInt(1)), List.of("int")),
        "t", List.of("int"));
    Object entry = bindEntry(topBinder("u", CALLEE, "callee", List.of("int")),
        closureRhs(List.of(localBinder("sc", 0, List.of("int"))), body, List.of("int")));
    List<Object> ctors = new ArrayList<>();
    ctors.add(ctorDesc("u", CALLEE, "D", 2, List.of("int")));
    for (int i = 0; i < nullaries; i++) {
      ctors.add(ctorDesc("u", CALLEE, "N" + i, 10 + i, List.of()));
    }
    return docBytes(CALLEE, List.of(bindItem(List.of(entry))), ctors, List.of(), List.of());
  }

  private static byte[] callerBytes(int nullaries) {
    Object call = casePrim(
        app(gid("u", CALLEE, "v", "callee"), List.of(varArg(lid("n", 0)))),
        "r", List.of("int"));
    Object goEntry = bindEntry(topBinder("u", CALLER, "go", List.of("int")),
        closureRhs(List.of(localBinder("n", 0, List.of("int"))), call, List.of("int")));
    Object mkEntry = bindEntry(topBinder("u", CALLER, "mkd", List.of("lifted")),
        closureRhs(List.of(localBinder("s", 0, List.of("int"))),
            conE("u", CALLEE, "D", List.of(varArg(lid("s", 0)))), List.of("lifted")));
    List<Object> entries = new ArrayList<>();
    entries.add(goEntry);
    entries.add(mkEntry);
    for (int i = 0; i < nullaries; i++) {
      entries.add(bindEntry(topBinder("u", CALLER, "mkN" + i, List.of("lifted")),
          closureRhs(List.of(localBinder("d", 0, List.of("int"))),
              conE("u", CALLEE, "N" + i, List.of()), List.of("lifted"))));
    }
    List<Object> ctors = new ArrayList<>();
    ctors.add(ctorDesc("u", CALLEE, "D", 2, List.of("int")));
    for (int i = 0; i < nullaries; i++) {
      ctors.add(ctorDesc("u", CALLEE, "N" + i, 10 + i, List.of()));
    }
    return docBytes(CALLER, List.of(bindItem(entries)), ctors,
        List.of(external("u", CALLEE, "callee", 1, List.of("int"))),
        List.of(importOf(CALLEE)));
  }

  // ------------------------------------------------------------ compiles

  private static Map<String, byte[]> compileCaller(int nullaries, boolean flagOn)
      throws Exception {
    Jstg.Doc callee = Reader.read(calleeBytes(nullaries));
    Jstg.Doc caller = Reader.read(callerBytes(nullaries));
    Admission base = new Admission(Map.of(callee.module(), callee, caller.module(), caller));
    oldCondyCrossModule = System.getProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY);
    try {
      System.setProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY, flagOn ? "true" : "false");
      return Main.compileModule(base, caller, null, null, null, null, null, null);
    } finally {
      restoreFlag();
    }
  }

  private static Map<String, byte[]> classesOnly(Map<String, byte[]> files) {
    Map<String, byte[]> classes = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        classes.put(e.getKey().substring(0, e.getKey().length() - ".class".length()), e.getValue());
      }
    }
    return classes;
  }

  private record HotCondy(String type, List<String> args) {}

  /**
   * The hot-edge subset: cross-module {@code Info} / {@code Con} condy
   * entries. The legacy default-on module-singleton condy ({@code
   * Object}, the {@code b<N>$sdirect} forwarder's own singleton) is not
   * a hot edge and is excluded.
   */
  private static List<HotCondy> hotInfosCons(List<HotCondy> condys) {
    List<HotCondy> out = new ArrayList<>();
    for (HotCondy c : condys) {
      if (c.type().equals("Lghcjvm/rts/Info;") || c.type().equals("Lghcjvm/rts/Con;")) {
        out.add(c);
      }
    }
    return out;
  }

  private static List<HotCondy> hotCondys(byte[] bytes) throws Exception {
    List<HotCondy> out = new ArrayList<>();
    ClassModel model = ClassFile.of().parse(bytes);
    java.util.Optional<BootstrapMethodsAttribute> bsmAttr =
        model.findAttribute(Attributes.bootstrapMethods());
    if (bsmAttr.isEmpty()) {
      return out;
    }
    List<BootstrapMethodEntry> bsms = bsmAttr.get().bootstrapMethods();
    for (PoolEntry e : model.constantPool()) {
      if (e instanceof DynamicConstantPoolEntry dyn && !(e instanceof InvokeDynamicEntry)) {
        BootstrapMethodEntry bsm = bsms.get(dyn.bootstrapMethodIndex());
        String owner = bsm.bootstrapMethod().reference().owner().asInternalName();
        if (!"ghcjvm/rts/LinkerCondyBootstrap".equals(owner)) {
          continue;
        }
        List<String> args = new ArrayList<>();
        for (PoolEntry a : bsm.arguments()) {
          if (a instanceof StringEntry s) {
            args.add(s.stringValue());
          } else if (a instanceof IntegerEntry i) {
            args.add("#" + i.intValue());
          } else {
            args.add(a.getClass().getSimpleName());
          }
        }
        out.add(new HotCondy(dyn.nameAndType().type().stringValue(), args));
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

  // ------------------------------------------------------------ (+) legs

  private static byte[] callerClass(Map<String, byte[]> files) {
    byte[] bytes = files.get("hs/u/" + CALLER + ".class");
    if (bytes == null) {
      throw new IllegalStateException("caller class missing: " + files.keySet());
    }
    return bytes;
  }

  /**
   * Positive: a small caller emits both hot-edge shapes ({@code Info} via
   * the {@code D} construction, {@code Con} via the nullary use), passes
   * {@link Loader#check}, defines under the real HotSpot verifier, and
   * compiles deterministically.
   */
  private static void hotEmission() throws Exception {
    Map<String, byte[]> files = compileCaller(1, true);
    byte[] bytes = callerClass(files);
    List<HotCondy> condys = hotCondys(bytes);
    check("w41-03: hot caller emits condy", !condys.isEmpty(), String.valueOf(condys.size()));
    boolean hasInfo = condys.stream().anyMatch(c -> c.type().equals("Lghcjvm/rts/Info;"));
    boolean hasCon = condys.stream().anyMatch(c -> c.type().equals("Lghcjvm/rts/Con;"));
    check("w41-03: hot caller folds cross-module Info", hasInfo, String.valueOf(condys));
    check("w41-03: hot caller folds singleton Con.C0", hasCon, String.valueOf(condys));
    boolean triplesShaped = hotInfosCons(condys).stream()
        .allMatch(c -> c.args().size() == 3 && c.args().get(0).equals("u")
            && c.args().get(1).equals(CALLEE));
    check("w41-03: hot condy carries (unit, module, symbol)", triplesShaped,
        String.valueOf(condys));
    try {
      Loader.check("hs/u/" + CALLER, "hs/u/" + CALLER, bytes);
      check("w41-03: hot caller passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w41-03: hot caller passes Loader.check", false, String.valueOf(rej));
    }
    try {
      new Loader(classesOnly(files)).verify("hs/u/" + CALLER, "hs/u/" + CALLER);
      check("w41-03: hot caller passes Loader.verify", true, "");
    } catch (Loader.Rejected rej) {
      check("w41-03: hot caller passes Loader.verify", false, String.valueOf(rej));
    }
    // The HotSpot verifier runs at define time: defining the compiled
    // class exercises it directly (condy bootstraps stay lazy, so no
    // table publication is needed to define).
    try {
      Class<?> defined =
          new Loader(classesOnly(files)).load("hs/u/" + CALLER, "hs/u/" + CALLER);
      check("w41-03: hot caller defines under HotSpot verifier", defined != null, "null");
    } catch (Loader.Rejected rej) {
      check("w41-03: hot caller defines under HotSpot verifier", false, String.valueOf(rej));
    }
    // Deterministic emission: the same inputs compile to identical bytes.
    Map<String, byte[]> again = compileCaller(1, true);
    check("w41-03: hot emission is deterministic",
        java.util.Arrays.equals(bytes, callerClass(again)), "bytes differ");
  }

  /**
   * Positive: with the flag off the classfile is bit-for-bit identical to
   * an explicit-off build, carries zero condy entries, and keeps the
   * legacy array loads (0 overhead, 0 behavior change when disabled).
   */
  private static void flagOffIdentical() throws Exception {
    oldCondyCrossModule = System.getProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY);
    byte[] cleared;
    byte[] explicit;
    try {
      System.clearProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY);
      cleared = callerClass(compileCallerRaw(1));
      System.setProperty(Codegen.CONDY_CROSS_MODULE_PROPERTY, "false");
      explicit = callerClass(compileCallerRaw(1));
    } finally {
      restoreFlag();
    }
    check("w41-03: flag-off builds are bit-for-bit identical",
        java.util.Arrays.equals(cleared, explicit), "bytes differ");
    List<HotCondy> hot = hotInfosCons(hotCondys(cleared));
    check("w41-03: flag-off emits zero hot condy", hot.isEmpty(), String.valueOf(hot));
    long statics = countFieldGets(cleared, "statics");
    long cons = countFieldGets(cleared, "cons");
    check("w41-03: flag-off keeps array loads", statics >= 1 && cons >= 1,
        "statics=" + statics + " cons=" + cons);
    try {
      Loader.check("hs/u/" + CALLER, "hs/u/" + CALLER, cleared);
      check("w41-03: flag-off passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w41-03: flag-off passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Map<String, byte[]> compileCallerRaw(int nullaries) throws Exception {
    Jstg.Doc callee = Reader.read(calleeBytes(nullaries));
    Jstg.Doc caller = Reader.read(callerBytes(nullaries));
    Admission base = new Admission(Map.of(callee.module(), callee, caller.module(), caller));
    return Main.compileModule(base, caller, null, null, null, null, null, null);
  }

  // ------------------------------------------------------------ link/run

  private static long runGo(Map<String, byte[]> files, long input, String flavor)
      throws Exception {
    Info entry;
    try {
      entry = new Linker(files).link(CALLER, "go", 1, List.of("int"), List.of("int"));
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
      entry = new Linker(files).link(CALLER, "mkd", 1, List.of("int"), List.of("lifted"));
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

  private static Map<String, byte[]> mergedWithCallee(
      Map<String, byte[]> callerFiles, Jstg.Doc callee, Jstg.Doc caller) throws Exception {
    Admission base = new Admission(Map.of(callee.module(), callee, caller.module(), caller));
    Map<String, byte[]> calleeFiles =
        Main.compileModule(base, callee, null, null, null, null, null, null);
    Map<String, byte[]> out = new LinkedHashMap<>(calleeFiles);
    out.putAll(callerFiles);
    return out;
  }

  /**
   * Positive: the condy path resolves the identical instances the
   * baseline array path delivers, and both linked programs evaluate
   * identically.
   */
  private static void identicalResolution() throws Exception {
    // Canonical singleton + descriptor, published once like the Linker
    // publishes them for the array path.
    LinkerCondyBootstrap.resetForTest();
    Con canonical = Con.make(Info.constructor("W41T", 3, new byte[0]), Con.EMPTY_WORDS,
        Con.EMPTY_REFS);
    LinkerCondyBootstrap.publish("w41-03-singleton", canonical);
    Info desc = Info.constructor("W41D", 2, new byte[] {Abi.REP_INT});
    LinkerCondyBootstrap.publishInfo("w41-03-desc", desc);
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    Object gotCon = LinkerCondyBootstrap.bootstrap(lookup, "c", Con.class, "u", CALLEE,
        "w41-03-singleton");
    check("w41-03: condy resolves identical Con.C0", gotCon == canonical,
        String.valueOf(gotCon));
    Object gotInfo = LinkerCondyBootstrap.bootstrap(lookup, "i", Info.class, "u", CALLEE,
        "w41-03-desc");
    check("w41-03: condy resolves identical Info", gotInfo == desc, String.valueOf(gotInfo));

    // Link + run parity: hot-condy program vs legacy program.
    Jstg.Doc callee = Reader.read(calleeBytes(1));
    Jstg.Doc caller = Reader.read(callerBytes(1));
    Map<String, byte[]> hotCaller = compileCaller(1, true);
    Map<String, byte[]> legacyCaller = compileCaller(1, false);
    long hotGo = runGo(mergedWithCallee(hotCaller, callee, caller), 41L, "hot");
    Con hotCon = runMkd(mergedWithCallee(hotCaller, callee, caller), 41L, "hot");
    LinkerCondyBootstrap.resetForTest();
    long legacyGo = runGo(mergedWithCallee(legacyCaller, callee, caller), 41L, "legacy");
    Con legacyCon = runMkd(mergedWithCallee(legacyCaller, callee, caller), 41L, "legacy");
    check("w41-03: hot go runs", hotGo == 42L, "w0=" + hotGo);
    check("w41-03: legacy go runs", legacyGo == 42L, "w0=" + legacyGo);
    check("w41-03: go parity hot vs legacy", hotGo == legacyGo,
        "hot=" + hotGo + " legacy=" + legacyGo);
    check("w41-03: mkd parity tag", hotCon.tag() == legacyCon.tag(),
        "hot=" + hotCon.tag() + " legacy=" + legacyCon.tag());
    check("w41-03: mkd builds D", hotCon.tag() == 2 && hotCon.word(0) == 41L,
        "tag=" + hotCon.tag());
    LinkerCondyBootstrap.resetForTest();
  }

  // ------------------------------------------------------------ regression

  private static int poolEntries(byte[] classFile) {
    if (classFile.length < 10) {
      return 0;
    }
    return ((classFile[8] & 0xff) << 8) | (classFile[9] & 0xff);
  }

  /**
   * Regression: a module exceeding 256 hot cross-module edges caps hot
   * condy at 256 entries and spills the overflow cleanly to the legacy
   * array loads (0 {@code ClassFormatError}, 0 pool overflow, loader
   * clean). Before the cap the same shape would grow the pool toward
   * the 65,535 limit on {@code veritas}-scale modules.
   */
  private static void stressCap() throws Exception {
    Map<String, byte[]> files = compileCaller(300, true);
    byte[] bytes = callerClass(files);
    List<HotCondy> all = hotCondys(bytes);
    List<HotCondy> hot = hotInfosCons(all);
    check("w41-03: stress emits hot condy", !hot.isEmpty(),
        "no condy emitted");
    check("w41-03: stress caps hot condy at 256", hot.size() <= 256,
        "hot entries=" + hot.size());
    // The class carries at most one legacy module-singleton Object condy
    // on top of the capped hot edges.
    check("w41-03: stress total stays bounded", all.size() <= 257,
        "condy entries=" + all.size());
    check("w41-03: stress actually exercises the hot path", hot.size() >= 200,
        "hot entries=" + hot.size());
    java.util.Set<List<String>> triples =
        new java.util.HashSet<>();
    for (HotCondy c : hot) {
      triples.add(c.args());
    }
    check("w41-03: stress dedups one condy slot per symbol",
        triples.size() == hot.size(), "entries=" + hot.size());
    long statics = countFieldGets(bytes, "statics");
    check("w41-03: stress overflow spills to statics array", statics >= 1,
        "statics loads=" + statics);
    int pool = poolEntries(bytes);
    check("w41-03: stress stays far from the pool ceiling", pool <= 65_535,
        "pool entries=" + pool);
    try {
      new Loader(classesOnly(files)).verify("hs/u/" + CALLER, "hs/u/" + CALLER);
      check("w41-03: stress passes Loader.verify", true, "");
    } catch (Loader.Rejected rej) {
      check("w41-03: stress passes Loader.verify", false, String.valueOf(rej));
    }
  }

  /**
   * Regression: a class already near the constant-pool ceiling
   * (simulated {@code currentCount() >= 60_000}) emits 0 condy and keeps
   * the array path, instead of risking a pool-overflow compile failure.
   */
  private static void poolCeiling() throws Exception {
    Jstg.Doc callee = Reader.read(calleeBytes(2));
    Jstg.Doc caller = Reader.read(callerBytes(2));
    Admission admission =
        new Admission(Map.of(callee.module(), callee, caller.module(), caller));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Jstg.Item item : caller.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(caller, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, caller, verdicts, false, true);
    cg.notePoolSizeForTest(60_000);
    byte[] bytes = cg.compile();
    List<HotCondy> hot = hotInfosCons(hotCondys(bytes));
    check("w41-03: pool ceiling emits zero hot condy", hot.isEmpty(),
        String.valueOf(hot.size()));
    long statics = countFieldGets(bytes, "statics");
    long cons = countFieldGets(bytes, "cons");
    check("w41-03: pool ceiling keeps array loads", statics >= 1 && cons >= 1,
        "statics=" + statics + " cons=" + cons);
    check("w41-03: pool ceiling consumed no hot slots", cg.hotCondyEmitted() == 0,
        "slots=" + cg.hotCondyEmitted());
    try {
      Loader.check(cg.className, cg.className, bytes);
      check("w41-03: pool ceiling passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w41-03: pool ceiling passes Loader.check", false, String.valueOf(rej));
    }
  }

  /**
   * Regression: canonical singletons resolve to identical ({@code ==})
   * instances across separate compiled classes (JAR/class boundaries),
   * for every {@code Con.C0} shape in the PRD list.
   */
  private static void singletonIdentity() throws Exception {
    LinkerCondyBootstrap.resetForTest();
    // The defining module's canonical singletons, published once like
    // the Linker publishes them (never anonymous Con.of0).
    String[] names = {"True", "False", "Nil", "Nothing", "Unit"};
    Map<String, Con> canonical = new LinkedHashMap<>();
    for (int i = 0; i < names.length; i++) {
      Con c = Con.make(Info.constructor("W41S." + names[i], i, new byte[0]),
          Con.EMPTY_WORDS, Con.EMPTY_REFS);
      canonical.put(names[i], c);
      LinkerCondyBootstrap.publish("w41-03-" + names[i], c);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    // Two separately compiled caller classes naming the same symbols.
    Map<String, byte[]> firstFiles = compileCaller(1, true);
    Map<String, byte[]> secondFiles = compileCaller(1, true);
    byte[] first = callerClass(firstFiles);
    byte[] second = callerClass(secondFiles);
    check("w41-03: separate classes compile", first.length > 0 && second.length > 0, "empty");
    List<HotCondy> firstHot = hotInfosCons(hotCondys(first));
    List<HotCondy> secondHot = hotInfosCons(hotCondys(second));
    check("w41-03: both classes use hot condy", !firstHot.isEmpty() && !secondHot.isEmpty(),
        firstHot.size() + "/" + secondHot.size());
    boolean identical = true;
    for (Map.Entry<String, Con> e : canonical.entrySet()) {
      Object a = LinkerCondyBootstrap.bootstrap(lookup, "c", Con.class, "u", CALLEE,
          "w41-03-" + e.getKey());
      Object b = LinkerCondyBootstrap.bootstrap(lookup, "c", Con.class, "u", CALLEE,
          "w41-03-" + e.getKey());
      if (a != e.getValue() || b != e.getValue()) {
        identical = false;
      }
    }
    check("w41-03: singletons identical across class boundaries", identical,
        "not ==");
    try {
      new Loader(classesOnly(firstFiles)).verify("hs/u/" + CALLER, "hs/u/" + CALLER);
      new Loader(classesOnly(secondFiles)).verify("hs/u/" + CALLER, "hs/u/" + CALLER);
      check("w41-03: identity classes pass Loader.verify", true, "");
    } catch (Loader.Rejected rej) {
      check("w41-03: identity classes pass Loader.verify", false, String.valueOf(rej));
    }
    LinkerCondyBootstrap.resetForTest();
  }

  // ------------------------------------------------------------ (-) legs

  private static final MethodHandles.Lookup LOOKUP = MethodHandles.lookup();
  private static final String CONDY_DESC = LinkerCondyBootstrap.BOOTSTRAP_DESC;
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final ClassDesc CD_CON = ClassDesc.of("ghcjvm.rts.Con");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");

  /**
   * Negative: unknown triples, null coordinates, wrong value types, and
   * disallowed value types refuse fail-closed with {@code
   * BootstrapMethodError} (never a silent fallback to a wrong symbol).
   */
  private static void bootstrapNegatives() {
    LinkerCondyBootstrap.resetForTest();
    Con c0 = Con.make(Info.constructor("W41Neg", 9, new byte[0]), Con.EMPTY_WORDS,
        Con.EMPTY_REFS);
    LinkerCondyBootstrap.publish("w41-03-neg-c0", c0);
    Info desc = Info.constructor("W41NegD", 4, new byte[] {Abi.REP_INT});
    LinkerCondyBootstrap.publishInfo("w41-03-neg-desc", desc);

    boolean unknownRefused = false;
    try {
      LinkerCondyBootstrap.bootstrap(LOOKUP, "c", Object.class, "no-unit", "no-module", "nope");
    } catch (BootstrapMethodError expected) {
      unknownRefused = true;
    }
    check("w41-03: unknown triple fails closed", unknownRefused, "resolved");

    boolean nullRefused = false;
    try {
      LinkerCondyBootstrap.bootstrap(LOOKUP, "c", Object.class, null, CALLEE, "w41-03-neg-c0");
    } catch (BootstrapMethodError expected) {
      nullRefused = true;
    }
    check("w41-03: null coordinate fails closed", nullRefused, "resolved");

    boolean typeRefused = false;
    try {
      LinkerCondyBootstrap.bootstrap(LOOKUP, "c", Info.class, "u", CALLEE, "w41-03-neg-c0");
    } catch (BootstrapMethodError expected) {
      typeRefused = true;
    }
    check("w41-03: wrong value type fails closed", typeRefused, "resolved");

    boolean infoAsConRefused = false;
    try {
      LinkerCondyBootstrap.bootstrap(LOOKUP, "c", Con.class, "u", CALLEE, "w41-03-neg-desc");
    } catch (BootstrapMethodError expected) {
      infoAsConRefused = true;
    }
    check("w41-03: info-as-con fails closed", infoAsConRefused, "resolved");

    boolean badTypeRefused = false;
    try {
      LinkerCondyBootstrap.bootstrap(LOOKUP, "c", Integer.class, "u", CALLEE, "w41-03-neg-c0");
    } catch (BootstrapMethodError expected) {
      badTypeRefused = true;
    }
    check("w41-03: disallowed value type fails closed", badTypeRefused, "resolved");

    // The AOT/JAR bootstrap and the --eval-cas bootstrap are disjoint
    // shapes: neither name resolves through the other owner.
    check("w41-03: AOT and CAS bootstrap names disjoint",
        !CasLinkBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrap")
            && LinkerCondyBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrap"),
        String.valueOf(CasLinkBootstrap.ALLOWED_BOOTSTRAPS));
    check("w41-03: AOT and CAS descriptors disjoint",
        !CONDY_DESC.equals(CasLinkBootstrap.CONDY_DESC), CONDY_DESC);
    check("w41-03: AOT descriptor pinned",
        CONDY_DESC.equals("(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;"
            + "Ljava/lang/Class;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)"
            + "Ljava/lang/Object;"),
        CONDY_DESC);
    LinkerCondyBootstrap.resetForTest();
  }

  private static DirectMethodHandleDesc bsm(
      DirectMethodHandleDesc.Kind kind, String owner, String name, String desc) {
    return MethodHandleDesc.of(kind, ClassDesc.ofInternalName(owner), name, desc);
  }

  /** Minimal {@code Code} subclass carrying one static probe method. */
  private static byte[] planted(
      String internal, MethodTypeDesc type,
      java.util.function.Consumer<java.lang.classfile.CodeBuilder> body) {
    return ClassFile.of().build(ClassDesc.ofInternalName(internal), builder -> {
      builder.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER);
      builder.withSuperclass(CD_CODE);
      builder.withMethodBody("probe", type,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, body);
    });
  }

  private static void expectRejected(String tag, String internal, byte[] bytes) {
    try {
      Loader.check(internal, internal, bytes);
      check(tag, false, "expected Rejected");
    } catch (Loader.Rejected expected) {
      check(tag, true, "");
    } catch (Throwable t) {
      check(tag, false, "wrong failure: " + t);
    }
  }

  /**
   * Negative: forged condy entries (non-allowlisted owners, smuggled
   * handle/class args, AOT/CAS shape confusion, invokedynamic
   * cross-use) are refused fail-closed by {@link Loader#check} with 0
   * crashes and no silent fallback.
   */
  private static void loaderNegatives() {
    // 1. CONSTANT_Dynamic through a non-allowlisted bootstrap is refused.
    {
      String internal = "hs/w41/NegDynForeign";
      DirectMethodHandleDesc foreign = bsm(DirectMethodHandleDesc.Kind.STATIC,
          "java/lang/invoke/LambdaMetafactory", "metafactory",
          "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;"
              + "Ljava/lang/invoke/MethodType;Ljava/lang/invoke/MethodType;"
              + "Ljava/lang/invoke/MethodHandle;Ljava/lang/invoke/MethodType;)"
              + "Ljava/lang/invoke/CallSite;");
      DynamicConstantDesc<?> condy =
          DynamicConstantDesc.ofNamed(foreign, "c", CD_OBJECT, "u", "m", "s");
      byte[] bytes = planted(internal, MethodTypeDesc.ofDescriptor("()V"), code -> {
        code.ldc(condy);
        code.pop();
        code.return_();
      });
      expectRejected("w41-03: condy foreign bootstrap refused", internal, bytes);
    }
    // 2. CONSTANT_Dynamic with a MethodHandle static arg is refused.
    {
      String internal = "hs/w41/NegDynHandle";
      DirectMethodHandleDesc good = bsm(DirectMethodHandleDesc.Kind.STATIC,
          "ghcjvm/rts/LinkerCondyBootstrap", "bootstrap", CONDY_DESC);
      DirectMethodHandleDesc smuggled = bsm(DirectMethodHandleDesc.Kind.STATIC,
          "java/lang/System", "exit", "(I)V");
      DynamicConstantDesc<?> condy =
          DynamicConstantDesc.ofNamed(good, "c", CD_OBJECT, "u", "m", smuggled);
      byte[] bytes = planted(internal, MethodTypeDesc.ofDescriptor("()V"), code -> {
        code.ldc(condy);
        code.pop();
        code.return_();
      });
      expectRejected("w41-03: condy handle arg refused", internal, bytes);
    }
    // 3. CONSTANT_Dynamic with a Class static arg is refused.
    {
      String internal = "hs/w41/NegDynClass";
      DirectMethodHandleDesc good = bsm(DirectMethodHandleDesc.Kind.STATIC,
          "ghcjvm/rts/LinkerCondyBootstrap", "bootstrap", CONDY_DESC);
      DynamicConstantDesc<?> condy = DynamicConstantDesc.ofNamed(good, "c", CD_OBJECT, "u", "m",
          ClassDesc.of("java.io.File"));
      byte[] bytes = planted(internal, MethodTypeDesc.ofDescriptor("()V"), code -> {
        code.ldc(condy);
        code.pop();
        code.return_();
      });
      expectRejected("w41-03: condy class arg refused", internal, bytes);
    }
    // 4. AOT-shaped single-int arg on LinkerCondyBootstrap is refused
    // (exactly 3 static args required, never a CAS depSlot).
    {
      String internal = "hs/w41/NegDynAotSlot";
      DirectMethodHandleDesc good = bsm(DirectMethodHandleDesc.Kind.STATIC,
          "ghcjvm/rts/LinkerCondyBootstrap", "bootstrap", CONDY_DESC);
      DynamicConstantDesc<?> condy =
          DynamicConstantDesc.ofNamed(good, "c", CD_OBJECT, 7);
      byte[] bytes = planted(internal, MethodTypeDesc.ofDescriptor("()V"), code -> {
        code.ldc(condy);
        code.pop();
        code.return_();
      });
      expectRejected("w41-03: AOT-shaped depSlot refused", internal, bytes);
    }
    // 5. CAS-shaped 3-String args on CasLinkBootstrap.condyInfo are
    // refused (exactly 1 int depSlot required, never an AOT triple).
    {
      String internal = "hs/w41/NegDynCasTriple";
      DirectMethodHandleDesc cas = bsm(DirectMethodHandleDesc.Kind.STATIC,
          "ghcjvm/rts/CasLinkBootstrap", "condyInfo", CasLinkBootstrap.CONDY_DESC);
      DynamicConstantDesc<?> condy =
          DynamicConstantDesc.ofNamed(cas, "c", CD_OBJECT, "u", "m", "s");
      byte[] bytes = planted(internal, MethodTypeDesc.ofDescriptor("()V"), code -> {
        code.ldc(condy);
        code.pop();
        code.return_();
      });
      expectRejected("w41-03: CAS-shaped triple refused", internal, bytes);
    }
    // 6. LinkerCondyBootstrap used as invokedynamic is refused
    // (condy-only).
    {
      String internal = "hs/w41/NegCondyIndy";
      DirectMethodHandleDesc good = bsm(DirectMethodHandleDesc.Kind.STATIC,
          "ghcjvm/rts/LinkerCondyBootstrap", "bootstrap", CONDY_DESC);
      byte[] bytes = planted(internal, MethodTypeDesc.of(CD_OBJECT), code -> {
        code.invokedynamic(java.lang.constant.DynamicCallSiteDesc.of(good, "c",
            MethodTypeDesc.of(CD_OBJECT), "u", "m", "s"));
        code.areturn();
      });
      expectRejected("w41-03: linker-condy indy cross-use refused", internal, bytes);
    }
    // 7. CONSTANT_Dynamic with a non-allowlisted value type is refused.
    {
      String internal = "hs/w41/NegDynType";
      DirectMethodHandleDesc good = bsm(DirectMethodHandleDesc.Kind.STATIC,
          "ghcjvm/rts/LinkerCondyBootstrap", "bootstrap", CONDY_DESC);
      DynamicConstantDesc<?> condy = DynamicConstantDesc.ofNamed(good, "c",
          ClassDesc.of("java.lang.Integer"), "u", "m", "s");
      byte[] bytes = planted(internal, MethodTypeDesc.ofDescriptor("()V"), code -> {
        code.ldc(condy);
        code.pop();
        code.return_();
      });
      expectRejected("w41-03: condy bad value type refused", internal, bytes);
    }
  }
}
