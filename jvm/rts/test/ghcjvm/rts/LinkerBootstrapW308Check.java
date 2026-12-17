// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.util.HashMap;
import java.util.Map;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * W308 triad check for the linker/condy bootstrap lanes: malformed
 * (null/empty) bootstrap sites, Loader requests, and PrePruneValidate
 * inputs refuse fail-closed with typed diagnostics instead of linking a
 * fallback site, running the demand hook, crashing with a bare NPE, or
 * forging an attestation. Positive legs keep the settled-immutable,
 * import-fallback, and attestation paths working end to end.
 */
public final class LinkerBootstrapW308Check {
  private LinkerBootstrapW308Check() {}

  private static int failures;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) {
      failures++;
    }
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static boolean refusedAs(Class<?> type, ThrowingRunnable r) {
    try {
      r.run();
      return false;
    } catch (Throwable e) {
      return type.isInstance(e);
    }
  }

  private static Info dummyInfo() {
    return new Info(null, 3, Abi.FUNCTION, "M.f", 0, 0, 1, 0, 0, new byte[0]);
  }

  public static void main(String[] argv) throws Exception {
    // Regression: empty condy coordinates refused before the demand hook.
    LinkerCondyBootstrap.resetForTest();
    boolean[] hookRan = {false};
    LinkerCondyBootstrap.setDemandMaterializer(
        m -> {
          hookRan[0] = true;
          return true;
        });
    check("reg-condy-empty-symbol-refused-no-hook",
        refusedAs(BootstrapMethodError.class,
            () -> LinkerCondyBootstrap.bootstrap(null, "site", Object.class, "u", "M", ""))
            && !hookRan[0]);
    check("reg-condy-empty-name-refused",
        refusedAs(BootstrapMethodError.class,
            () -> LinkerCondyBootstrap.bootstrap(null, "", Object.class, "u", "M", "s"))
            && !hookRan[0]);
    LinkerCondyBootstrap.clearDemandMaterializer();

    // Regression: null import invocation name refused, not linked.
    ImportBootstrap.resetForTests();
    MethodType scalar = MethodType.methodType(int.class, Fiber.class);
    check("reg-import-null-name-refused",
        refusedAs(IllegalArgumentException.class,
            () -> ImportBootstrap.bootstrap(
                MethodHandles.lookup(), null, scalar, "u", "M", "s", 0)));
    check("reg-import-unboxed-empty-name-refused",
        refusedAs(IllegalArgumentException.class,
            () -> ImportBootstrap.bootstrapUnboxed(
                MethodHandles.lookup(), "", scalar, "u", "M", "s", 0)));

    // Regression: Loader null requests refuse typed, never bare NPE.
    Loader loader = new Loader(Map.of("hs/x/M", new byte[] {1, 2, 3}));
    check("reg-loader-verify-null-name-rejected",
        refusedAs(Loader.Rejected.class, () -> loader.verify(null, "hs/x/M")));
    check("reg-loader-load-null-prefix-rejected",
        refusedAs(Loader.Rejected.class, () -> loader.load("hs/x/M", null)));
    check("reg-loader-companions-null-rejected",
        refusedAs(Loader.Rejected.class, () -> loader.loadCompanions(null)));

    // Regression: PrePruneValidate null snapshot / duplicate --jar.
    check("reg-prune-null-snapshot-load",
        PrePruneValidate.validate(null).rc() == Abi.EXIT_LOAD
            && PrePruneValidate.validate(null).sha() == null);
    check("reg-prune-dup-jar-usage",
        PrePruneValidate.run(new String[] {"--jar", "/nope/a.jar", "--jar", "/nope/b.jar"})
            == Abi.EXIT_USAGE);
    check("reg-prune-null-argv-usage",
        PrePruneValidate.run(null) == Abi.EXIT_USAGE);

    // Positive: settled condy value still resolves identically.
    Con con = Con.of0(7);
    LinkerCondyBootstrap.publish("M#k", con);
    check("pos-condy-resolve",
        LinkerCondyBootstrap.bootstrap(null, "site", Con.class, "u", "M", "M#k") == con);

    // Positive: valid unregistered import site links a mutable fallback.
    check("pos-import-fallback-site",
        ImportBootstrap.bootstrap(MethodHandles.lookup(), "dep", scalar, "u", "M", "s", 0)
            instanceof MutableCallSite);

    // Positive: garbage bytes refuse as Rejected; missing entry is LINK.
    check("pos-loader-garbage-rejected",
        refusedAs(Loader.Rejected.class,
            () -> Loader.check("hs/x/M", "hs/x/M", new byte[] {9, 9, 9})));
    ByteArrayOutputStream bos = new ByteArrayOutputStream();
    try (ZipOutputStream zos = new ZipOutputStream(bos)) {
      zos.putNextEntry(new ZipEntry("other.txt"));
      zos.write(0x41);
      zos.closeEntry();
    }
    check("pos-prune-noentry-link",
        PrePruneValidate.validate(bos.toByteArray()).rc() == Abi.EXIT_LINK);
    check("pos-prune-attest-valid",
        PrePruneValidate.attestJson("/tmp/a b.jar", "00ff")
            .equals("{\"validated\":true,\"jar\":\"/tmp/a b.jar\",\"sha256\":\"00ff\"}"));

    // Negative: null/wrong-typed condy and malformed import sites.
    check("neg-condy-null-type-refused",
        refusedAs(BootstrapMethodError.class,
            () -> LinkerCondyBootstrap.bootstrap(null, "site", null, "u", "M", "M#k")));
    check("neg-condy-wrong-type-refused",
        refusedAs(BootstrapMethodError.class,
            () -> LinkerCondyBootstrap.bootstrap(null, "site", Info.class, "u", "M", "M#k")));
    check("neg-import-register-empty-refused",
        refusedAs(IllegalArgumentException.class,
            () -> ImportBootstrap.register("", "M", "s", dummyInfo())));
    check("neg-import-null-type-refused",
        refusedAs(IllegalArgumentException.class,
            () -> ImportBootstrap.bootstrap(
                MethodHandles.lookup(), "dep", null, "u", "M", "s", 0)));
    check("neg-import-empty-symbol-refused",
        refusedAs(IllegalArgumentException.class,
            () -> ImportBootstrap.bootstrap(
                MethodHandles.lookup(), "dep", scalar, "u", "M", "", 0)));

    // Negative: Loader constructor/check and attestation forgeries.
    Map<String, byte[]> nullValue = new HashMap<>();
    nullValue.put("hs/x/M", null);
    check("neg-loader-ctor-null-map-refused",
        refusedAs(IllegalArgumentException.class, () -> new Loader(null)));
    check("neg-loader-ctor-null-bytes-refused",
        refusedAs(IllegalArgumentException.class, () -> new Loader(nullValue)));
    check("neg-loader-check-null-bytes-rejected",
        refusedAs(Loader.Rejected.class,
            () -> Loader.check("hs/x/M", "hs/x/M", null)));
    check("neg-attest-null-sha-refused",
        refusedAs(IllegalArgumentException.class,
            () -> PrePruneValidate.attestJson("/tmp/x.jar", null)));
    check("neg-attest-empty-sha-refused",
        refusedAs(IllegalArgumentException.class,
            () -> PrePruneValidate.attestJson("/tmp/x.jar", "")));
    check("neg-attest-null-path-refused",
        refusedAs(IllegalArgumentException.class,
            () -> PrePruneValidate.attestJson(null, "ab")));

    LinkerCondyBootstrap.resetForTest();
    ImportBootstrap.resetForTests();
    if (failures != 0) {
      System.out.println("w308-probe FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w308-probe PASS");
  }
}
