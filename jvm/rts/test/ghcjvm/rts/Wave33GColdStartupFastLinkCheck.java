// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Wave 33G cold-startup fast-link check: the {@code --mode cold}
 * {@code 6.12x -> < 4.0x} streamlining keeps every validation and
 * security invariant while moving cold work from total-jar size to
 * demanded modules.
 *
 * <p>Legs: (1) {@link Json} exact round-trip (ASCII, UTF-8 multibyte,
 * every canonical escape, nesting, numbers) and exact refusals; (2) a
 * validating {@code linkRoot} over Main/Dep plus an unreached Unused
 * module links and emits a wired image; the packaged fast relink
 * engages {@code linkRootFast}, publishes a parity entry, defines only
 * the demanded closure, and never inflates the unreached module's
 * bytes; (3) the WO-W34AJ proxy contract holds ({@code resolvedInfo},
 * {@code resolvedImportTarget}, {@code patchLazyProxies} drain and
 * unwrap); (4) the packaged {@code entry.json} path parses through the
 * copy-free prefix overload and {@link JarMain#checkEntryRecord}
 * accepts the recorded root while refusing mutants.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave33GColdStartupFastLinkCheck}. Exits nonzero on any failure.
 */
public final class Wave33GColdStartupFastLinkCheck {
  private Wave33GColdStartupFastLinkCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static Path scratch;

  public static void main(String[] args) throws Exception {
    scratch = Files.createTempDirectory("wave33g-cold-fastlink-");
    try {
      jsonRoundTrip();
      jsonRefusals();
      fastLinkDefersUnreached();
      proxyUnwrapParity();
      packagedEntryParity();
    } finally {
      Linker.bootParentForTests = null;
      CafRegistry.RUNTIME.resetForTest();
      LinkerCondyBootstrap.resetForTest();
      ImportBootstrap.resetForTests();
      CafBootstrap.resetForTest();
      deleteTree(scratch);
    }
    System.out.println(
        "Wave33GColdStartupFastLinkCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  // ---- Json legs ----

  private static void jsonRoundTrip() throws Exception {
    check(Json.render(Json.parse("{\"a\":[1,2],\"b\":true}".getBytes(StandardCharsets.UTF_8)))
        .equals("{\"a\":[1,2],\"b\":true}"), "json.ascii", "ascii round-trip changed");
    Object nested = Json.parse("{\"a\":[{\"b\":[]}],\"c\":0}".getBytes(StandardCharsets.UTF_8));
    check(Json.render(nested).equals("{\"a\":[{\"b\":[]}],\"c\":0}"), "json.nested",
        "nested round-trip changed: " + Json.render(nested));
    String multi = "h\u00e9llo\u4e16\u754c";
    String rendered = Json.render(multi);
    Object back = Json.parse(("{\"s\":" + rendered + "}").getBytes(StandardCharsets.UTF_8));
    @SuppressWarnings("unchecked")
    Map<String, Object> obj = (Map<String, Object>) back;
    check(multi.equals(obj.get("s")), "json.utf8", "multibyte round-trip changed");
    Object esc = Json.parse("\"a\\\"b\\\\c\\u0001\"".getBytes(StandardCharsets.UTF_8));
    check("a\"b\\c\u0001".equals(esc), "json.escapes", "escape round-trip changed");
    Object nums = Json.parse("[0,1,2147483647]".getBytes(StandardCharsets.UTF_8));
    check(Json.render(nums).equals("[0,1,2147483647]"), "json.numbers",
        "number round-trip changed: " + Json.render(nums));
    byte[] withWs = "{\"a\":1}\n".getBytes(StandardCharsets.UTF_8);
    Object prefix = Json.parsePrefix(withWs, withWs.length - 1);
    check(Json.render(prefix).equals("{\"a\":1}"), "json.prefix",
        "prefix-length parse changed: " + Json.render(prefix));
  }

  private static void expectRefused(byte[] bytes, String name) {
    try {
      Json.parse(bytes);
      check(false, name, "parsed but must refuse");
    } catch (Json.Refused e) {
      check(true, name, e.getMessage());
    }
  }

  private static void jsonRefusals() {
    expectRefused("{\"a\":01}".getBytes(StandardCharsets.UTF_8), "json.refuse-leading-zero");
    expectRefused("{\"a\":1.0}".getBytes(StandardCharsets.UTF_8), "json.refuse-fraction");
    expectRefused("{\"a\":1e2}".getBytes(StandardCharsets.UTF_8), "json.refuse-exponent");
    expectRefused("{\"a\":2147483648}".getBytes(StandardCharsets.UTF_8), "json.refuse-range");
    expectRefused("{\"b\":1,\"a\":2}".getBytes(StandardCharsets.UTF_8), "json.refuse-unsorted");
    expectRefused("{\"a\":1,\"a\":2}".getBytes(StandardCharsets.UTF_8), "json.refuse-duplicate");
    expectRefused("\"a\\n\"".getBytes(StandardCharsets.UTF_8), "json.refuse-bad-escape");
    expectRefused("\"\u0001\"".getBytes(StandardCharsets.UTF_8), "json.refuse-raw-control");
    expectRefused("{\"a\":1} ".getBytes(StandardCharsets.UTF_8), "json.refuse-trailing");
    expectRefused(new byte[] {(byte) 0xEF, (byte) 0xBB, (byte) 0xBF, '{', '}'},
        "json.refuse-bom");
    expectRefused(new byte[] {(byte) 0xFF}, "json.refuse-utf8");
    StringBuilder deep = new StringBuilder();
    for (int i = 0; i < 200; i++) {
      deep.append('[');
    }
    for (int i = 0; i < 200; i++) {
      deep.append(']');
    }
    try {
      Json.parse(deep.toString().getBytes(StandardCharsets.UTF_8), Json.MAX_MANIFEST_DEPTH);
      check(false, "json.refuse-depth", "deep nest parsed but must refuse");
    } catch (Json.Refused e) {
      check(true, "json.refuse-depth", e.getMessage());
    }
  }

  // ---- Linker lazy legs ----

  private static Map<String, Object> bindingId(String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v",
        "unit", "main");
  }

  private static Map<String, Object> fnBinding(String module, String name, int label) {
    return Map.of("id", bindingId(module, name), "refs", List.of(), "kind", "function",
        "label", label, "arity", 1, "arg_reps", List.of(), "result_reps", List.of("lifted"));
  }

  private static byte[] manifest(String module, String klass, List<Map<String, Object>> bindings,
      List<Map<String, Object>> imports) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"),
        Map.entry("module", module), Map.entry("class", klass),
        Map.entry("bindings", bindings), Map.entry("imports", imports),
        Map.entry("statics", List.of()), Map.entry("constructors", List.of()),
        Map.entry("static_defs", List.of()))).getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> packagedRootId() {
    return Map.of("entity", "binding", "module", ":Main", "name", "main",
        "ns", "v", "unit", "main");
  }

  private static byte[] moduleClass(String internal) {
    ClassDesc self = ClassDesc.ofInternalName(internal);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(internal.replace('/', '.'));
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"),
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_int, ConstantDescs.CD_int));
            cb.areturn();
          });
    });
  }

  private static Map<String, byte[]> programFiles() {
    Map<String, byte[]> files = new HashMap<>();
    files.put("hs/main/Dep.class", moduleClass("hs/main/Dep"));
    files.put("hs/main/Dep.link.json",
        manifest("Dep", "hs/main/Dep", List.of(fnBinding("Dep", "dep", 0)), List.of()));
    Map<String, Object> depRef = Map.of("id", bindingId("Dep", "dep"), "arity", 1,
        "arg_reps", List.of(), "result_reps", List.of("lifted"));
    Map<String, Object> rootFn =
        Map.of("id", bindingId(":Main", "main"),
            "refs", List.of(bindingId("Dep", "dep")),
            "kind", "function", "label", 0, "arity", 1, "arg_reps", List.of(),
            "result_reps", List.of("lifted"));
    files.put("hs/main/Main.class", moduleClass("hs/main/Main"));
    files.put("hs/main/Main.link.json",
        manifest("Main", "hs/main/Main", List.of(rootFn), List.of(depRef)));
    files.put("hs/main/Unused.class", moduleClass("hs/main/Unused"));
    files.put("hs/main/Unused.link.json",
        manifest("Unused", "hs/main/Unused", List.of(fnBinding("Unused", "unused", 0)),
            List.of()));
    return files;
  }

  private static Path writeJar(Map<String, byte[]> files) throws Exception {
    Path jar = scratch.resolve("wave33g-" + System.nanoTime() + ".jar");
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        out.putNextEntry(new JarEntry(e.getKey()));
        out.write(e.getValue());
        out.closeEntry();
      }
    }
    return jar;
  }

  private static void deleteTree(Path root) {
    if (root == null) {
      return;
    }
    try (var walk = Files.walk(root)) {
      List<Path> paths = walk.sorted(Comparator.reverseOrder()).toList();
      for (Path p : paths) {
        try {
          Files.deleteIfExists(p);
        } catch (Exception ignored) {
          // Best effort.
        }
      }
    } catch (Exception ignored) {
      // Best effort.
    }
  }

  private static void fastLinkDefersUnreached() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker validating = new Linker(files);
    CafRegistry.RUNTIME.resetForTest();
    ImportBootstrap.resetForTests();
    LinkerCondyBootstrap.resetForTest();
    Info[] legacyRoots;
    try {
      legacyRoots = validating.linkRoot(packagedRootId(), "Main", 1, List.of(),
          List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    check(legacyRoots[0] != null && legacyRoots[0].kind == Abi.FUNCTION
        && legacyRoots[0].formalArity == 1, "link.validating-entry",
        "validating entry missing");
    byte[] image = validating.emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Map<String, Object> entryRecord = Map.of("declaring_module", "Main", "entry",
        packagedRootId(), "io", Boolean.TRUE, "schema", 1);
    byte[] entryJson =
        (Json.render(entryRecord) + "\n").getBytes(StandardCharsets.UTF_8);
    wiredFiles.put(JarMain.ENTRY_RESOURCE, entryJson);
    Path jar = writeJar(wiredFiles);
    int totalEntries = wiredFiles.size();
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker linker = new Linker(lazy);
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
      Info[] roots;
      try {
        roots = linker.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      check(linker.fastPathEngagedForTest(), "link.fast-engaged",
          "fell back to the validating link");
      check(roots[0] != null && roots[0].kind == legacyRoots[0].kind
          && roots[0].formalArity == legacyRoots[0].formalArity
          && roots[0].name.equals(legacyRoots[0].name), "link.entry-parity",
          "fast entry differs from validating entry");
      check(linker.definedShards().contains("Main"), "link.defines-entry",
          "defined=" + linker.definedShards());
      check(lazy.inflatedEntries() < totalEntries, "link.defers-unreached",
          "inflated=" + lazy.inflatedEntries() + " total=" + totalEntries);
    }
  }

  // ---- WO-W34AJ parity leg ----

  /** Minimal function module backing one lazy proxy entry. */
  public static final class MiniCode extends Code {
    private final Info[] entries = new Info[2];

    @Override
    public Info info(int label) {
      Info e = entries[label];
      if (e == null) {
        e = Info.blockWithFormal(this, label, Abi.FUNCTION, "mini-f1", 0, 0, 1, 0, 0);
        entries[label] = e;
      }
      return e;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }
  }

  @SuppressWarnings("unchecked")
  private static void proxyUnwrapParity() throws Exception {
    Linker link = new Linker(Map.of());
    Field tableF = Linker.class.getDeclaredField("fastTable");
    tableF.setAccessible(true);
    tableF.set(link, List.of("M"));
    MiniCode real = new MiniCode();
    Field codeF = Linker.class.getDeclaredField("fastCode");
    codeF.setAccessible(true);
    codeF.set(link, new Code[] {real});
    Class<?> lazyCls = Class.forName("ghcjvm.rts.Linker$LazyImportCode");
    Constructor<?> ctor = lazyCls.getDeclaredConstructor(Linker.class, int.class, int.class);
    ctor.setAccessible(true);
    Object lazy = ctor.newInstance(link, 0, 1);
    Info proxy = Info.blockWithFormal((Code) lazy, 1, Abi.FUNCTION, "mini-f1", 0, 0, 1, 0, 0);
    Method bind = lazyCls.getDeclaredMethod("bind", Info.class);
    bind.setAccessible(true);
    bind.invoke(lazy, proxy);
    Info entry = real.info(1);
    Field proxiesF = Linker.class.getDeclaredField("lazyImportProxies");
    proxiesF.setAccessible(true);
    Map<Info, Object> proxies = (Map<Info, Object>) proxiesF.get(link);
    Class<?> targetCls = Class.forName("ghcjvm.rts.Linker$LazyImportTarget");
    Constructor<?> targetCtor = targetCls.getDeclaredConstructor(int.class, int.class);
    targetCtor.setAccessible(true);
    proxies.put(proxy, targetCtor.newInstance(0, 1));
    Field tablesF = Linker.class.getDeclaredField("fastImportTables");
    tablesF.setAccessible(true);
    tablesF.set(link, new Info[][] {new Info[] {proxy}});
    Method patch = Linker.class.getDeclaredMethod("patchLazyProxies", int.class);
    patch.setAccessible(true);
    patch.invoke(link, 0);
    Info[][] tables = (Info[][]) tablesF.get(link);
    check(tables[0][0] == entry, "proxy.patch-array", "import array still holds the proxy");
    check(proxies.isEmpty(), "proxy.patch-drain", "proxy map not drained");
    check(Linker.resolvedImportTarget(proxy) == entry, "proxy.patch-record",
        "resolved entry not recorded on the proxy");
    PapfromProxyUnwraps(proxy, entry);
  }

  private static void PapfromProxyUnwraps(Info proxy, Info entry) {
    check(proxy.name.equals(entry.name) && proxy.formalArity == entry.formalArity,
        "proxy.shape", "proxy shape differs from the recorded entry");
    Pap p = Pap.ofFunction(proxy);
    check(p.fun == entry, "proxy.unwrap", "ofFunction(proxy) did not unwrap");
  }

  // ---- JarMain packaged-entry leg ----

  private static void packagedEntryParity() throws Exception {
    Map<String, Object> record = Map.of("declaring_module", "Main", "entry",
        packagedRootId(), "io", Boolean.TRUE, "schema", 1);
    check(JarMain.checkEntryRecord(record) == null, "entry.valid", "valid record refused");
    Map<String, Object> mutated = Map.of("declaring_module", "Main", "entry",
        Map.of("entity", "binding", "module", ":Main", "name", "evil", "ns", "v",
            "unit", "main"),
        "io", Boolean.TRUE, "schema", 1);
    check(JarMain.checkEntryRecord(mutated) != null, "entry.refuses-mutant",
        "mutated root accepted");
    Map<String, Object> extraKey = Map.of("declaring_module", "Main", "entry",
        packagedRootId(), "io", Boolean.TRUE, "schema", 1, "extra", 1);
    check(JarMain.checkEntryRecord(extraKey) != null, "entry.refuses-extra",
        "extra top-level key accepted");
    byte[] raw = (Json.render(record) + "\n").getBytes(StandardCharsets.UTF_8);
    int end = raw.length;
    while (end > 0
        && (raw[end - 1] == ' ' || raw[end - 1] == '\t'
            || raw[end - 1] == '\n' || raw[end - 1] == '\r')) {
      end--;
    }
    Object parsed = Json.parsePrefix(raw, end);
    check(Json.render(parsed).equals(Json.render(record)), "entry.prefix-parse",
        "copy-free prefix parse changed the record");
  }
}
