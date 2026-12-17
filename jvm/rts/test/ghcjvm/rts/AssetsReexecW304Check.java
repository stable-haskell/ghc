// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/** W304 triad check: NativeAssets/Reexec/ManifestStorage/UnitPaths/CasLinkBootstrap edges. */
public final class AssetsReexecW304Check {
  private AssetsReexecW304Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private interface Run {
    void run() throws Exception;
  }

  private static void expect(String name, Class<? extends Throwable> type, String needle, Run r) {
    try {
      r.run();
      check(name, false, "no refusal");
    } catch (Throwable t) {
      String m = String.valueOf(t.getMessage());
      check(name, type.isInstance(t) && m.contains(needle), t.getClass().getName() + ": " + m);
    }
  }

  public static void main(String[] args) throws Exception {
    unitPaths();
    manifest();
    cas();
    reexec();
    nativeAssets();
    wired();
    System.out.println("AssetsReexecW304Check: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  private static void unitPaths() {
    check("unit.identity", UnitPaths.encodeUnit("ghc-internal").equals("ghc-internal"), "");
    check("unit.dotted", UnitPaths.encodeUnit("pkg-1.0").equals("pkg-1zi0"), UnitPaths.encodeUnit("pkg-1.0"));
    check("module.prefix", UnitPaths.modulePrefix("base", "GHC.Base").equals("hs/base/GHC/Base"), "");
    expect("module.null", IllegalArgumentException.class, "module", () -> UnitPaths.modulePrefix("base", null));
    expect("module.empty", IllegalArgumentException.class, "module", () -> UnitPaths.modulePrefix("base", ""));
    expect("module.doubledot", IllegalArgumentException.class, "module", () -> UnitPaths.modulePrefix("base", "GHC..Base"));
    expect("module.trailing", IllegalArgumentException.class, "module", () -> UnitPaths.modulePrefix("base", "GHC."));
    expect("module.leading", IllegalArgumentException.class, "module", () -> UnitPaths.modulePrefix("base", ".GHC"));
    expect("module.slash", IllegalArgumentException.class, "module", () -> UnitPaths.modulePrefix("base", "GHC/Base"));
    expect("unit.empty", IllegalArgumentException.class, "unit", () -> UnitPaths.encodeUnit(""));
  }

  private static void manifest() {
    ManifestStorage st = new ManifestStorage();
    check("manifest.empty", st.freeze(Map.of()).isEmpty(), "");
    expect("manifest.freeze-null", NullPointerException.class, "freeze", () -> st.freeze(null));
    expect("manifest.share-null", NullPointerException.class, "share", () -> st.share(null));
    Map<String, Object> wide = new LinkedHashMap<>();
    for (int i = 0; i < 20; i++) {
      wide.put("k" + i, "v" + i);
    }
    Map<String, Object> frozen = st.freeze(new LinkedHashMap<>(wide));
    Map<String, Object> alias = new HashMap<>(wide);
    Map<String, Object> frozenAlias = st.freeze(alias);
    alias.put("k0", "MUTATED");
    alias.put("extra", "x");
    check("manifest.wide-copy", frozenAlias.get("k0").equals("v0") && !frozenAlias.containsKey("extra"), String.valueOf(frozenAlias.get("k0")));
    check("manifest.wide-size", frozen.size() == 20, "" + frozen.size());
    Map<String, Object> withNull = new LinkedHashMap<>();
    withNull.put("a", null);
    withNull.put("b", "x");
    Map<String, Object> f = st.freeze(withNull);
    check("manifest.nullval-contains", f.containsKey("a") && f.get("a") == null, f.keySet().toString());
    boolean iterated = false;
    try {
      for (Map.Entry<String, Object> e : f.entrySet()) {
        iterated = true;
      }
    } catch (RuntimeException e) {
      iterated = false;
    }
    check("manifest.nullval-iterate", iterated && f.equals(withNull), "");
  }

  private static void cas() throws Exception {
    Info info = Info.constructor("W304.Box", 1, new byte[] {Abi.REP_REF});
    CasClassData data = new CasClassData(Map.of(2, info), null, null);
    check("cas.positive", data.info(2) == info && CasLinkBootstrap.condyInfoForTest(data, Object.class, 2) == info, "");
    expect("cas.negative-slot", IllegalArgumentException.class, "negative",
        () -> new CasClassData(Map.of(-1, info), null, null));
    Map<Integer, Object> nullVal = new HashMap<>();
    nullVal.put(0, null);
    expect("cas.null-value", IllegalArgumentException.class, "null value",
        () -> new CasClassData(null, nullVal, null));
    expect("caslink.null-data", BootstrapMethodError.class, "null CasClassData",
        () -> CasLinkBootstrap.condyInfoForTest(null, Info.class, 0));
    expect("caslink.bad-type", BootstrapMethodError.class, "java.lang.String",
        () -> CasLinkBootstrap.condyInfoForTest(data, String.class, 2));
    CasHiddenLoader loader = new CasHiddenLoader(Path.of("."));
    check("loader.candidate-null", loader.candidate(null) == null, "NPE or non-null");
    expect("loader.empty-sandbox", CasHiddenLoader.EvalLimitException.class, "sandbox",
        () -> loader.requireInSandbox(""));
    expect("loader.negative-alloc", IllegalArgumentException.class, "allocLimitBytes",
        () -> CasHiddenLoader.checkAllocation(null, 0L, -1L));
    Map<String, CasHiddenLoader.SccUnit> units =
        Map.of("a", new CasHiddenLoader.SccUnit("c/A", "c/", new byte[] {1}, List.of(), false));
    expect("loader.null-classdata", IllegalStateException.class, "a",
        () -> loader.linkBottomUp(units, k -> null));
    check("loader.empty-dag", loader.linkBottomUp(Map.of(), null).isEmpty(), "");
  }

  private static void reexec() {
    List<String> argv = Reexec.execArgv("<java>", Path.of("/tmp/x/self.jar"), List.of("a b", "+RTS", "-p"));
    check("reexec.verbatim-args", argv.subList(argv.size() - 3, argv.size()).equals(List.of("a b", "+RTS", "-p")), argv.toString());
    expect("reexec.nul-arg", IllegalStateException.class, "NUL",
        () -> Reexec.execArgv("<java>", Path.of("/tmp/x/self.jar"), List.of("a\u0000b")));
    List<String> withNull = new ArrayList<>();
    withNull.add(null);
    expect("reexec.null-arg", IllegalStateException.class, "null",
        () -> Reexec.execArgv("<java>", Path.of("/tmp/x/self.jar"), withNull));
    expect("reexec.nul-trace", IllegalStateException.class, "NUL",
        () -> Reexec.execArgv("<java>", Path.of("/tmp/x/self.jar"), List.of(), List.of(), "t\u0000x"));
  }

  private static void nativeAssets() throws Exception {
    Path scratch = Files.createTempDirectory("w304-assets");
    try {
      Path owned = NativeAssets.createExclusiveDir(scratch.resolve("owned-w304"));
      Files.writeString(owned.resolve("libx.so"), "bytes");
      NativeAssets.releasePackagedAssets(owned);
      check("assets.release-deletes", !Files.exists(owned), "");
      expect("assets.double-release", IllegalStateException.class, "never returned",
          () -> NativeAssets.releasePackagedAssets(owned));
      Path emptyJar = scratch.resolve("empty-index.jar");
      try (JarOutputStream jar = new JarOutputStream(Files.newOutputStream(emptyJar))) {
        jar.putNextEntry(new JarEntry(NativeAssets.INDEX_ENTRY));
        jar.closeEntry();
      }
      expect("assets.empty-index-jar", IllegalStateException.class, "index is empty",
          () -> NativeAssets.bindPackagedAssets(emptyJar));
      String sha = "0".repeat(64);
      String idx = "{\"schema\":1,\"assets\":[{\"path\":\"native/darwin64/../../evil.so\","
          + "\"sha256\":\"" + sha + "\",\"role\":\"signal\"}]}";
      Path slipJar = scratch.resolve("slip.jar");
      try (JarOutputStream jar = new JarOutputStream(Files.newOutputStream(slipJar))) {
        jar.putNextEntry(new JarEntry(NativeAssets.INDEX_ENTRY));
        jar.write(idx.getBytes(StandardCharsets.UTF_8));
        jar.closeEntry();
      }
      expect("assets.zip-slip", IllegalStateException.class, "REFUSED: NativeAssets",
          () -> NativeAssets.bindPackagedAssets(slipJar));
    } finally {
      try (var walk = Files.walk(scratch)) {
        walk.sorted(java.util.Comparator.reverseOrder()).forEach(p -> {
          try {
            Files.deleteIfExists(p);
          } catch (Exception ignored) {
          }
        });
      }
    }
  }

  private static void wired() {
    expect("wired.empty", Linker.Refused.class, "empty", () -> WiredImage.parse(new byte[0]));
    expect("wired.null", Linker.Refused.class, "missing", () -> WiredImage.parse(null));
    expect("wired.short", Linker.Refused.class, "truncated", () -> WiredImage.parse(new byte[] {1, 2, 3}));
  }
}
