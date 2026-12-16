// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.OutputStream;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Exact (unit, module) linker identity triad (bkprun04/05 regression).
 *
 * <p>Regression: two Backpack instantiations of module P (units p1/p2)
 * in one jar died at run-time link with "duplicate manifest for module
 * P" because manifests were keyed by bare module name. Positive legs
 * link simultaneous same-name units (P twice; System.FilePath from two
 * units) through imports, the lazy-jar path, explicit-unit entry, and
 * exact roots; negative legs refuse true same-(unit,module) duplicates,
 * corrupt path-unit manifests, ambiguous bare entries, absent explicit
 * units, and wrong-declaring roots — every refusal fail-closed.
 *
 * <p>Run: {@code java ghcjvm.rts.LinkerUnitModuleIdentityCheck} (same
 * classpath/sourcepath wiring as the other rts checks).
 */
public final class LinkerUnitModuleIdentityCheck {
  private LinkerUnitModuleIdentityCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private interface LinkCall {
    void run() throws Exception;
  }

  private static String outcome(LinkCall call) {
    try {
      call.run();
      return "linked";
    } catch (Linker.Refused e) {
      return "refused: " + e.getMessage();
    } catch (Loader.Rejected e) {
      return "rejected: " + e.getMessage();
    } catch (Json.Refused e) {
      return "json: " + e.getMessage();
    } catch (Exception e) {
      return "other: " + e;
    }
  }

  /** Linker-constructor generated-class stub (mirrors SelfCheck.module). */
  private static byte[] module(String name, boolean throwing) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc infoMt = MethodTypeDesc.of(info, code, ConstantDescs.CD_int, ConstantDescs.CD_int,
        ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
        ConstantDescs.CD_int, ConstantDescs.CD_int);
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        if (throwing) {
          cb.aconst_null();
          cb.athrow();
        } else {
          cb.return_();
        }
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int,
          ClassDesc.of("ghcjvm.rts.Fiber")), ClassFile.ACC_PUBLIC, cb -> {
        cb.ldc(Abi.DONE);
        cb.ireturn();
      });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int), ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.iload(1);
        cb.ldc(Abi.FUNCTION);
        cb.ldc(name);
        cb.iconst_0();
        cb.iconst_0();
        cb.iconst_1();
        cb.iconst_0();
        cb.iconst_0();
        cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal", infoMt);
        cb.areturn();
      });
    });
  }

  private static Map<String, Object> id(String unit, String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v", "unit", unit);
  }

  private static Map<String, Object> function(String unit, String module, String name, List<Object> refs) {
    return Map.of("id", id(unit, module, name), "refs", refs, "kind", "function", "label", 0,
        "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int"));
  }

  private static byte[] manifest(String unit, String module, String className,
      List<Object> bindings, List<Object> imports) {
    return Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3), Map.entry("rts_abi", Abi.RTS_ABI),
        Map.entry("unit", unit), Map.entry("module", module), Map.entry("class", className),
        Map.entry("bindings", bindings), Map.entry("imports", imports),
        Map.entry("statics", List.of()), Map.entry("constructors", List.of()),
        Map.entry("static_defs", List.of()))).getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> imp(String unit, String module, String name) {
    return Map.of("id", id(unit, module, name), "arity", 1,
        "arg_reps", List.of("int"), "result_reps", List.of("int"));
  }

  /** Main(unit main) imports <unit,module>.f from both given units at once. */
  private static Map<String, byte[]> simultaneousJar(String module, String path, String u1, String u2,
      boolean secondThrowing) {
    Map<String, byte[]> jar = new HashMap<>();
    jar.put("hs/" + u1 + "/" + path + ".class", module("hs/" + u1 + "/" + path, false));
    jar.put("hs/" + u1 + "/" + path + ".link.json", manifest(u1, module, "hs/" + u1 + "/" + path,
        List.of(function(u1, module, "f", List.of())), List.of()));
    jar.put("hs/" + u2 + "/" + path + ".class", module("hs/" + u2 + "/" + path, secondThrowing));
    jar.put("hs/" + u2 + "/" + path + ".link.json", manifest(u2, module, "hs/" + u2 + "/" + path,
        List.of(function(u2, module, "f", List.of())), List.of()));
    jar.put("hs/main/Main.class", module("hs/main/Main", false));
    jar.put("hs/main/Main.link.json", manifest("main", "Main", "hs/main/Main",
        List.of(function("main", "Main", "entry",
            List.of(id(u1, module, "f"), id(u2, module, "f")))),
        List.of(imp(u1, module, "f"), imp(u2, module, "f"))));
    return jar;
  }

  private static void simultaneousUnitsLink() {
    String out = outcome(() -> new Linker(simultaneousJar("P", "P", "p1", "p2", false))
        .link("Main", "entry", 1, List.of("int"), List.of("int")));
    check("regression bkprun04-shape: two P instantiations in one jar link",
        out.equals("linked"), out);
    String dotted = outcome(() -> new Linker(simultaneousJar("System.FilePath", "System/FilePath", "fp1", "fp2", false))
        .link("Main", "entry", 1, List.of("int"), List.of("int")));
    check("positive: System.FilePath from two units simultaneously links",
        dotted.equals("linked"), dotted);
    String owner = outcome(() -> new Linker(simultaneousJar("P", "P", "p1", "p2", true))
        .link("Main", "entry", 1, List.of("int"), List.of("int")));
    check("positive exact-owner: second P instantiation is planned (throwing ctor reached)",
        owner.startsWith("rejected: ") && owner.contains("cannot be instantiated"), owner);
  }

  private static void explicitUnitAndRoots() {
    String explicit = outcome(() -> new Linker(simultaneousJar("P", "P", "p1", "p2", false))
        .link("p2", "P", "f", 1, List.of("int"), List.of("int")));
    check("positive explicit-unit disambiguation: link(p2,P,f) links", explicit.equals("linked"), explicit);
    String absent = outcome(() -> new Linker(simultaneousJar("P", "P", "p1", "p2", false))
        .link("nope", "P", "f", 1, List.of("int"), List.of("int")));
    check("negative explicit absent unit refuses (no cross-unit fallback)",
        absent.startsWith("refused: ") && absent.contains("nope.P.f"), absent);
    String root = outcome(() -> new Linker(simultaneousJar("P", "P", "p1", "p2", false))
        .linkRoot(id("p2", "P", "f"), "P", 1, List.of("int"), List.of("int")));
    check("positive exact root: rootId unit p2 declared in P links", root.equals("linked"), root);
    String wrongDeclaring = outcome(() -> new Linker(simultaneousJar("P", "P", "p1", "p2", false))
        .linkRoot(id("p2", "P", "f"), "Main", 1, List.of("int"), List.of("int")));
    check("negative root declared in wrong module refuses",
        wrongDeclaring.startsWith("refused: ") && wrongDeclaring.contains("no exported root binding"),
        wrongDeclaring);
  }

  private static void refusals() {
    Map<String, byte[]> dup = simultaneousJar("P", "P", "p1", "p2", false);
    dup.put("zz/P.link.json", manifest("p1", "P", "hs/p1/P",
        List.of(function("p1", "P", "f", List.of())), List.of()));
    String dupOut = outcome(() -> new Linker(dup).link("Main", "entry", 1, List.of("int"), List.of("int")));
    check("negative duplicate (unit,module) manifest refuses",
        dupOut.startsWith("refused: ") && dupOut.contains("duplicate manifest for module P of unit p1"), dupOut);
    Map<String, byte[]> corrupt = new HashMap<>();
    corrupt.put("hs/p1/P.class", module("hs/p1/P", false));
    corrupt.put("hs/p1/P.link.json", manifest("p2", "P", "hs/p2/P",
        List.of(function("p2", "P", "f", List.of())), List.of()));
    String corruptOut = outcome(() -> new Linker(corrupt).link("p2", "P", "f", 1, List.of("int"), List.of("int")));
    check("negative corrupt manifest (path unit != declared unit) refuses",
        corruptOut.startsWith("refused: ") && corruptOut.contains("does not match entry path unit"), corruptOut);
    String ambiguous = outcome(() -> new Linker(simultaneousJar("P", "P", "p1", "p2", false))
        .link("P", "f", 1, List.of("int"), List.of("int")));
    check("negative ambiguous bare entry refuses (no unqualified pick)",
        ambiguous.startsWith("refused: ") && ambiguous.contains("ambiguous entry P.f"), ambiguous);
  }

  private static void shardCountsExact() throws Exception {
    Linker linker = new Linker(simultaneousJar("P", "P", "p1", "p2", false));
    linker.link("Main", "entry", 1, List.of("int"), List.of("int"));
    check("regression shard counts: simultaneous same-name units count exactly (3, not collapsed 2)",
        linker.definedShardCount() == 3 && linker.verifiedShardCount() == 3,
        "defined=" + linker.definedShardCount() + " verified=" + linker.verifiedShardCount());
    check("positive shard snapshot: public snapshot keeps legacy bare names",
        linker.definedShards().equals(Set.of("Main", "P")), "defined=" + linker.definedShards());
  }

  private static void nulDiagnosticsAndIdentities() {
    Map<String, byte[]> missingId = new HashMap<>();
    missingId.put("hs/p1/P.class", module("hs/p1/P", false));
    missingId.put("hs/p1/P.link.json", manifest("p1", "P", "hs/p1/P",
        List.of(Map.of("kind", "function", "label", 0)), List.of()));
    String missingOut = outcome(() -> new Linker(missingId));
    check("regression NUL diagnostics: qualified identity renders dotted, never raw NUL",
        missingOut.startsWith("refused: ") && missingOut.contains("P.p1")
            && missingOut.indexOf('\u0000') < 0,
        missingOut);
    Map<String, String> nulModuleId = Map.of("entity", "binding", "module", "P\u0000x",
        "name", "f", "ns", "v", "unit", "p1");
    Map<String, byte[]> nulIdentity = new HashMap<>();
    nulIdentity.put("hs/p1/P.class", module("hs/p1/P", false));
    nulIdentity.put("hs/p1/P.link.json", manifest("p1", "P", "hs/p1/P",
        List.of(Map.of("id", nulModuleId, "refs", List.of(), "kind", "function", "label", 0,
            "arity", 1, "arg_reps", List.of("int"), "result_reps", List.of("int"))),
        List.of()));
    String nulOut = outcome(() -> new Linker(nulIdentity));
    check("negative NUL structural identity: binding id module field with NUL refuses",
        nulOut.startsWith("refused: ") && nulOut.contains("contains NUL")
            && nulOut.indexOf('\u0000') < 0,
        nulOut);
    Map<String, byte[]> nulName = new HashMap<>();
    nulName.put("hs/u/M.class", module("hs/u/M", false));
    nulName.put("hs/u/M.link.json", manifest("u", "M", "hs/u/M",
        List.of(function("u", "M", "entry", List.of()),
            function("u", "M", "a\u0000b", List.of()),
            function("u", "M", "a", List.of())),
        List.of()));
    String nameOut;
    boolean distinct;
    try {
      Linker linker = new Linker(nulName);
      distinct = linker.hasBinding("M", "a\u0000b") && linker.hasBinding("M", "a")
          && !linker.hasBinding("M", "a\u0000");
      nameOut = "constructed";
    } catch (Exception e) {
      distinct = false;
      nameOut = "other: " + e;
    }
    check("positive NUL name identity: name field NUL stays a distinct binding (f12 contract)",
        distinct, nameOut);
  }

  private static Object exactCafKey(Linker linker, String owner, String key) throws Exception {
    Method m = Linker.class.getDeclaredMethod("exactCafKey", String.class, String.class);
    m.setAccessible(true);
    try {
      return m.invoke(linker, owner, key);
    } catch (InvocationTargetException e) {
      throw e.getCause() instanceof Exception ex ? ex : e;
    }
  }

  private static void unitLessCafAlias() throws Exception {
    String unitLess = Json.render(Map.of("entity", "binding", "module", "P", "name", "caf", "ns", "v"));
    String carrying = Json.render(id("p1", "P", "caf"));
    Linker both = new Linker(simultaneousJar("P", "P", "p1", "p2", false));
    both.link("Main", "entry", 1, List.of("int"), List.of("int"));
    String aliasOut;
    try {
      Object rk = exactCafKey(both, "P\u0000p1", unitLess);
      aliasOut = "returned " + rk;
    } catch (Linker.Refused e) {
      aliasOut = "refused: " + e.getMessage();
    }
    check("regression unit-less CAF alias: simultaneous units refuse the ambiguous registry key",
        aliasOut.startsWith("refused: ") && aliasOut.contains("unit-less CAF alias")
            && aliasOut.indexOf('\u0000') < 0,
        aliasOut);
    Object exact = exactCafKey(both, "P\u0000p1", carrying);
    check("positive exact CAF key: unit-carrying key keeps its legacy registry key",
        ("P." + carrying).equals(exact), String.valueOf(exact));
    Map<String, byte[]> single = new HashMap<>();
    single.put("hs/p1/P.class", module("hs/p1/P", false));
    single.put("hs/p1/P.link.json", manifest("p1", "P", "hs/p1/P",
        List.of(function("p1", "P", "f", List.of())), List.of()));
    single.put("hs/main/Main.class", module("hs/main/Main", false));
    single.put("hs/main/Main.link.json", manifest("main", "Main", "hs/main/Main",
        List.of(function("main", "Main", "entry", List.of(id("p1", "P", "f")))),
        List.of(imp("p1", "P", "f"))));
    Linker one = new Linker(single);
    one.link("Main", "entry", 1, List.of("int"), List.of("int"));
    Object legacy = exactCafKey(one, "P\u0000p1", unitLess);
    check("positive unit-less CAF key: single-unit link keeps its legacy registry key",
        ("P." + unitLess).equals(legacy), String.valueOf(legacy));
  }

  private static void lazyJarLinks() throws Exception {
    Path jarFile = Files.createTempFile("linker-unitmodule", ".jar");
    try {
      try (OutputStream fos = Files.newOutputStream(jarFile);
          JarOutputStream jos = new JarOutputStream(fos)) {
        for (Map.Entry<String, byte[]> e : simultaneousJar("P", "P", "p1", "p2", false).entrySet()) {
          jos.putNextEntry(new JarEntry(e.getKey()));
          jos.write(e.getValue());
          jos.closeEntry();
        }
      }
      String out;
      boolean parsedBoth;
      try (Main.LazyJar lazy = Main.LazyJar.scan(jarFile.toString())) {
        Linker linker = new Linker(lazy);
        out = outcome(() -> linker.link("Main", "entry", 1, List.of("int"), List.of("int")));
        parsedBoth = linker.parsedManifestModules().containsAll(List.of("Main", "P"));
      }
      check("positive lazy jar: simultaneous P units link via on-demand manifests",
          out.equals("linked") && parsedBoth, out + " parsedBoth=" + parsedBoth);
    } finally {
      Files.deleteIfExists(jarFile);
    }
  }

  public static void main(String[] args) throws Exception {
    simultaneousUnitsLink();
    explicitUnitAndRoots();
    refusals();
    shardCountsExact();
    nulDiagnosticsAndIdentities();
    unitLessCafAlias();
    lazyJarLinks();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("LinkerUnitModuleIdentityCheck ok");
  }
}
