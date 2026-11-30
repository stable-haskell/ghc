// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Focused {@code getCCSOf#} slice check (Goal 0024 P5, C6 implementable).
 *
 * <p>Modes: {@code family} (default) emits the production {@link CcsFamily}
 * {@code getCCSOf#} emitter through a local Spec (frozen C6 section 5 shape,
 * not live registration) with relocated slots and decoys, verifies the stub,
 * and runs bottom-arg nonforcing (would-fault dummy, unevaluated thunk),
 * unlifted-object, and plain-object positives to the null token.
 * {@code registered} proves live {@code Primops.spec} shape plus admission
 * and full pipeline exec/refusals (post-coordinator wiring; fails on the
 * parent with {@code unsupported primop}, which is the failing-first red).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.compiler.CcsOfCheck [family|registered]}.
 */
public final class CcsOfCheck {
  private CcsOfCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void familyIdentity() {
    CcsFamily family = new CcsFamily();
    check("family-identity", family.id().equals("ccs"));
    check("family-emitters", family.emitters().keySet().equals(
        Set.of("getCurrentCCS#", "getCCSOf#", "clearCCS#")));
    check("family-handlers", family.handlers().keySet().equals(Set.of("clearCCS#")));
    check("family-codegen-owned", family.codegenOwned().equals(Set.of("clearCCS#"))
        && family.codegenOwned().equals(family.handlers().keySet()));
    check("family-control-effects", family.controlEffects().equals(Set.of("clearCCS#")));
  }

  private static Primops.Spec localSpec() {
    Primops.Emitter e = new CcsFamily().emitters().get("getCCSOf#");
    if (e == null) {
      throw new AssertionError("missing emitter getCCSOf#");
    }
    return new Primops.Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR), e);
  }

  private static void specShape() {
    Primops.Spec s = localSpec();
    check("shape-getCCSOf", s.arity() == 2 && s.results() == 2
        && s.argSlots() == 1 && s.resultSlots() == 1
        && s.argIsRef(0) && s.resultIsRef(1)
        && s.argReps().equals(List.of(Rep.LIFTED, Rep.VOID))
        && s.resultReps().equals(List.of(Rep.VOID, Rep.ADDR)));
  }

  /** Null-token by value semantics (Addr uses identity equals; eqAddr# is {@link Addr#eq}). */
  private static boolean isNull(Object o) {
    return o instanceof Addr a && Addr.nullAddr().eq(a);
  }

  /** Entered only if the emitter forces the dummy. */
  private static final class Forced extends Code {
    int calls;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "forced", 0, 1, 1, 0, 0);
    @Override public int run(int label, Fiber f) { calls++; return f.fault("ccs-of dummy forced"); }
    @Override public Info info(int label) { return self; }
  }

  /** Bottom thunk code: entered only if the emitter forces the object. */
  private static final class BottomCode extends Code {
    int calls;
    private Info self;
    BottomCode() {
      self = Info.thunk(this, 0, "bottom-thunk");
    }
    @Override public int run(int label, Fiber f) { calls++; return f.fault("ccs-of thunk forced"); }
    @Override public Info info(int label) { return self; }
  }

  /** Emit a (ref) -> ref stub with relocated slots and decoys. */
  private static MethodHandle emitStub(Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.CcsOfStub");
    java.lang.constant.MethodTypeDesc type = java.lang.constant.MethodTypeDesc.of(
        ClassDesc.of("java.lang.Object"), ClassDesc.of("java.lang.Object"));
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("go", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.aconst_null();
          cb.astore(0);
          cb.aconst_null();
          cb.astore(10);
          spec.emitter().emit(cb, new int[] {4}, new int[] {10});
          cb.aload(10);
          cb.areturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("stub verify failed");
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "go",
        MethodType.methodType(Object.class, Object.class));
  }

  private static Object callStub(MethodHandle stub, Object arg) throws Throwable {
    return stub.invokeExact(arg);
  }

  private static void familyExec() throws Throwable {
    MethodHandle stub = emitStub(localSpec());
    check("stub-verify", true);
    // Bottom-arg nonforcing: would-fault dummy never entered, null out.
    Forced forced = new Forced();
    Object out = callStub(stub, forced.self);
    check("exec-forced-null", isNull(out));
    check("exec-forced-never", forced.calls == 0);
    // Unevaluated thunk never entered, null out.
    BottomCode bottom = new BottomCode();
    Object outThunk = callStub(stub, new Thunk(bottom.self));
    check("exec-thunk-null", isNull(outThunk));
    check("exec-thunk-never", bottom.calls == 0);
    // Unlifted-object exec (representative ADDR carrier), null out.
    Object outUnlifted = callStub(stub, Addr.pure(123));
    check("exec-unlifted-null", isNull(outUnlifted));
    // Plain lifted object, null out.
    Object outPlain = callStub(stub, new Object());
    check("exec-plain-null", isNull(outPlain));
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShape();
    familyExec();
    System.out.println("ccsof-checks " + checks);
  }

  // Registered (live) helpers mirror CcsCheck for getCCSOf#.

  private static Map<String, Object> id(String module, String name) {
    return module == null ? Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0)
        : Map.of("entity", "binding", "unit", "main", "module", module, "ns", "v", "name", name);
  }
  private static Map<String, Object> global(String unit, String module, String name) {
    return Map.of("entity", "binding", "unit", unit, "module", module, "ns", "v", "name", name);
  }
  private static Map<String, Object> var(String name) { return Map.of("var", id(null, name)); }
  private static Map<String, Object> gvar(Map<String, Object> gid) { return Map.of("var", gid); }
  private static Map<String, Object> binder(String name, List<String> reps) { return Map.of("id", id(null, name), "reps", reps); }
  private static Map<String, Object> ccsOfOp(List<?> args, List<String> results) {
    return Map.of("e", "op", "op", Map.of("k", "primop", "name", "getCCSOf#"),
        "args", args, "result_reps", results);
  }
  private static Map<String, Object> soloDecl() {
    return Map.of("id", Map.of("entity", "constructor", "module", "GHC.Internal.Types", "name", "MkSolo#", "ns", "d", "unit", "ghc-internal"),
        "rep_arity", 1, "tag", 1,
        "tycon", Map.of("entity", "tycon", "module", "GHC.Internal.Types", "name", "Solo#", "ns", "t", "unit", "ghc-internal"),
        "unboxed", "tuple");
  }
  private static Map<String, Object> multiCase(Object scrut, String addrBinder, Object rhs) {
    return Map.of("e", "case", "scrut", scrut, "binder", binder("zb", List.of("addr")),
        "alt_type", Map.of("t", "multi", "arity", 1), "alts", List.of(Map.of(
            "con", Map.of("c", "data", "con", Map.of("entity", "constructor", "module", "GHC.Internal.Types",
                "name", "MkSolo#", "ns", "d", "unit", "ghc-internal")),
            "binders", List.of(binder(addrBinder, List.of("addr"))),
            "rhs", rhs)));
  }
  private static Map<String, Object> soloWrap(String name) {
    return Map.of("e", "con",
        "con", Map.of("entity", "constructor", "module", "GHC.Internal.Types", "name", "MkSolo#", "ns", "d", "unit", "ghc-internal"),
        "args", List.of(var(name)), "arg_reps", List.of());
  }
  private static Map<String, Object> voidExtern() {
    return Map.of("arity", 0, "details", "other",
        "id", Map.of("entity", "binding", "module", "GHC.Internal.Prim", "name", "void#", "ns", "v", "unit", "ghc-internal"),
        "lf", "absent", "reps", List.of());
  }
  private static Map<String, Object> binding(String module, String name, List<?> formals, Object body, Object results) {
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care", "free", List.of(), "args", formals, "body", body));
    if (results != null) { rhs.put("type_reps", results); }
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of("binder",
        Map.of("id", id(module, name), "reps", List.of("lifted"), "exported", true), "rhs", rhs)));
  }
  private static Map<String, Object> document(String module, List<Object> bindings, List<Object> externals) {
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"), Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "ccsof-check")), Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "cccccccccccccccccccccccccccccccc", "imports", List.of())), Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings), Map.entry("constructors", List.of(soloDecl())), Map.entry("tycons", List.of()), Map.entry("externals", externals));
  }
  private static Map<String, byte[]> compile(Path work, String module, Map<String, Object> doc) throws Exception {
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static void registeredMode() throws Exception {
    // Pre-wiring this throws IllegalArgumentException("unsupported primop …")
    // on the first spec, which is the failing-first red.
    Primops.Spec spec = Primops.spec("getCCSOf#");
    check("registered-supported", Primops.supported("getCCSOf#"));
    check("registered-shape", spec.arity() == 2 && spec.results() == 2
        && spec.argReps().equals(List.of(Rep.LIFTED, Rep.VOID))
        && spec.resultReps().equals(List.of(Rep.VOID, Rep.ADDR)));
    // Bare `a` is kind Type (lifted-only) per pinned primops.txt.pp, not
    // `a_levpoly` (touch# is the levpoly mirror; CCS is not). The emitter
    // never reads the object slot, but admission stays exact LIFTED.
    check("registered-lifted-only", !Primops.argRepPoly("getCCSOf#", 0) && !Primops.argRepPoly("getCCSOf#", 1));
    check("registered-not-control", !Primops.isControlEffect("getCCSOf#"));
    Path work = Files.createTempDirectory("ccsof-check-");
    mirrorAdmits(work);
    localExec(work);
    unliftedExec(work);
    refusals(work);
    System.out.println("ccsof-registered " + checks);
  }

  private static void mirrorAdmits(Path work) throws Exception {
    Map<String, Object> voidg = global("ghc-internal", "GHC.Internal.Prim", "void#");
    Object body = multiCase(ccsOfOp(List.of(var("obj"), gvar(voidg)), List.of("addr")), "addr", soloWrap("addr"));
    Map<String, Object> doc = document("CcsOfMirror", List.of(binding("CcsOfMirror", "entry",
        List.of(binder("obj", List.of("lifted")), binder("state", List.of())), body, List.of("addr"))), List.of(voidExtern()));
    Map<String, byte[]> files = compile(work, "CcsOfMirror", doc);
    String manifest = new String(files.get("hs/main/CcsOfMirror.link.json"), StandardCharsets.UTF_8);
    check("registered-mirror-admits", manifest.contains("\"kind\":\"function\""));
    Info entry = new Linker(files).link("CcsOfMirror", "entry", 2, List.of("lifted"), List.of("addr"));
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = new Object();
    f.next = entry;
    int status = Dispatcher.run(f);
    check("registered-mirror-status", status == Abi.DONE && f.faultMessage() == null);
    check("registered-mirror-null", isNull(f.r[0]));
    check("registered-mirror-stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void localExec(Path work) throws Exception {
    Object body = multiCase(ccsOfOp(List.of(var("obj"), var("state")), List.of("addr")), "a", soloWrap("a"));
    Map<String, Object> doc = document("CcsOfLocal", List.of(binding("CcsOfLocal", "entry",
        List.of(binder("obj", List.of("lifted")), binder("state", List.of())), body, List.of("addr"))), List.of());
    Info entry = new Linker(compile(work, "CcsOfLocal", doc)).link("CcsOfLocal", "entry", 2,
        List.of("lifted"), List.of("addr"));
    Forced forced = new Forced();
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = forced.self;
    f.next = entry;
    int status = Dispatcher.run(f);
    check("registered-local-status", status == Abi.DONE && f.faultMessage() == null);
    check("registered-local-null", isNull(f.r[0]));
    check("registered-local-never", forced.calls == 0);
    check("registered-local-stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  // Negative: an unlifted object is outside the pinned `a :: Type` shape,
  // so admission refuses it (exact LIFTED, got UNLIFTED) and the link
  // fails closed. Real sites pass lifted objects.
  private static void unliftedExec(Path work) throws Exception {
    Object body = multiCase(ccsOfOp(List.of(var("obj"), var("state")), List.of("addr")), "a", soloWrap("a"));
    Map<String, Object> doc = document("CcsOfUnlifted", List.of(binding("CcsOfUnlifted", "entry",
        List.of(binder("obj", List.of("unlifted")), binder("state", List.of())), body, List.of("addr"))), List.of());
    Map<String, byte[]> files = compile(work, "CcsOfUnlifted", doc);
    String manifest = new String(files.get("hs/main/CcsOfUnlifted.link.json"), StandardCharsets.UTF_8);
    check("registered-unlifted-refused", manifest.contains("argument 0 expects LIFTED"));
    try {
      new Linker(files).link("CcsOfUnlifted", "entry", 2, List.of("unlifted"), List.of("addr"));
      check("registered-unlifted-link", false);
    } catch (Linker.Refused r) {
      check("registered-unlifted-link", true);
    }
  }

  private static void refusals(Path work) throws Exception {
    Map<String, Object> voidg = global("ghc-internal", "GHC.Internal.Prim", "void#");
    refuse(work, "CcsOfArity1", List.of(gvar(voidg)), List.of("addr"),
        "with 1 arguments, arity 2", "arity-1");
    refuse(work, "CcsOfArity3", List.of(var("obj"), gvar(voidg), var("obj")), List.of("addr"),
        "with 3 arguments, arity 2", "arity-3");
    refuse(work, "CcsOfResults0", List.of(var("obj"), gvar(voidg)), List.of(),
        "with 0 results, expected 1 non-void", "result-count");
    refuse(work, "CcsOfResultLifted", List.of(var("obj"), gvar(voidg)), List.of("lifted"),
        "result 1 expects ADDR", "result-rep");
    Object body = multiCase(ccsOfOp(List.of(var("tok"), var("state")), List.of("addr")), "a", soloWrap("a"));
    Map<String, Object> doc = document("CcsOfVoidObj", List.of(binding("CcsOfVoidObj", "entry",
        List.of(binder("tok", List.of()), binder("state", List.of())), body, List.of("addr"))), List.of(voidExtern()));
    refuseDoc(work, "CcsOfVoidObj", doc, 2, List.of(), "argument 0 is zero-width", "void-obj");
  }

  private static void refuse(Path work, String module, List<?> args, List<String> results, String needle, String label) throws Exception {
    Object body = multiCase(ccsOfOp(args, results), "a", soloWrap("a"));
    Map<String, Object> doc = document(module, List.of(binding(module, "entry",
        List.of(binder("obj", List.of("lifted")), binder("state", List.of())), body, List.of("addr"))), List.of(voidExtern()));
    refuseDoc(work, module, doc, 2, List.of("lifted"), needle, label);
  }

  private static void refuseDoc(Path work, String module, Map<String, Object> doc, int arity, List<String> args,
      String needle, String label) throws Exception {
    Map<String, byte[]> files = compile(work, module, doc);
    String manifest = new String(files.get("hs/main/" + module + ".link.json"), StandardCharsets.UTF_8);
    check("registered-refusal-" + label, manifest.contains(needle));
    try {
      new Linker(files).link(module, "entry", arity, args, List.of("addr"));
      check("registered-link-" + label, false);
    } catch (Linker.Refused r) {
      check("registered-link-" + label, true);
    }
  }

  /**
   * Execute the actual frontend/compiler fixture (reg_suite haskell-diff).
   * Uses explicit throws, never {@code check} (which prints ok-lines that
   * would pollute the compared stdout).
   */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.getName().endsWith(".class") || entry.getName().endsWith(".link.json")) {
          try (var input = jar.getInputStream(entry)) {
            if (files.putIfAbsent(entry.getName(), input.readAllBytes()) != null) {
              throw new AssertionError("duplicate program entry " + entry.getName());
            }
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("CcsOfExec", "entry", 1, List.of("int"), List.of("int"));
    List<String> expected = Files.readAllLines(nativeOutput);
    if (expected.size() != 1) {
      throw new AssertionError("native corpus has " + expected.size() + " lines, expected 1");
    }
    Fiber fiber = new Fiber(100_000, 1000, true);
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("cannot reserve STOP frame");
    }
    fiber.pushInfo(Stop.frame(1, 0));
    fiber.w[0] = 0;
    fiber.next = entry;
    if (Dispatcher.run(fiber) != Abi.DONE) {
      throw new AssertionError("compiled Haskell execution failed");
    }
    if (fiber.faultMessage() != null) {
      throw new AssertionError("compiled Haskell fault: " + fiber.faultMessage());
    }
    String actual = Long.toString(fiber.w[0]);
    if (!expected.get(0).equals(actual)) {
      throw new AssertionError("native/JVM mismatch: expected=" + expected.get(0)
          + " actual=" + actual);
    }
    System.out.println(actual);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    String mode = args.length == 0 ? "family" : args[0];
    if (mode.equals("family")) {
      familyMode();
    } else if (mode.equals("registered")) {
      registeredMode();
    } else {
      throw new IllegalArgumentException("unknown mode " + mode);
    }
  }
}
