// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;

/**
 * W34Z narrow int-carrier FFI sites: int-carrier sites ({@code (int)int} /
 * {@code (int,int)int} / {@code (int,long)long} / {@code (int)void}) cover
 * the {@code int32}/{@code word32} lanes only (every smaller narrow lane
 * keeps the long carrier), and the bootstrap must bind verified 32-bit
 * leaves to the pristine exact-type handle with zero adapters. Every other
 * narrow lane keeps the {@code (long)long} carrier so the cached
 * already-masked handle binds directly.
 *
 * <p>Complete {@code +} / {@code -} / regression triad (INV-QUAL-007),
 * rep-driven and general: no benchmark, symbol, or helper is
 * special-cased (the fixture uses dedicated {@code w34z_} leaves):
 *
 * <ul>
 *   <li>{@code +}: 32-bit and mixed-width sites bind the pristine handle
 *       (reference equality with {@link MallocOps#planExactLeafHandle}),
 *       agree bit-for-bit with the long-lane path across signed/unsigned
 *       boundary values, preserve errno, and run void leaves.</li>
 *   <li>{@code -}: {@code word8}/{@code int16} (and by extension every
 *       non-32-bit narrow lane) keep the long carrier — no fake pristine
 *       handle exists for an {@code (int)int} site, and the linked
 *       {@code (long)long} target is the cached masked handle; an
 *       unresolvable symbol refuses loudly at call time and never
 *       synthesizes a result.</li>
 *   <li>regression: the linked 32-bit target must <em>be</em> the pristine
 *       handle, not the adapted long-lane handle — this fails if binding
 *       ever reverts to adaptation-only (the pre-W34Z shape paid
 *       explicit-cast plus result-filter adapter layers per call).</li>
 * </ul>
 *
 * <p>The compiler-emission half is out of scope for this slice: current
 * emission stays longs-only, pinned by the {@code
 * Wave20FfiIndyAndSmallMemIntrinsicCheck} narrow-rep indy count. This
 * check pins the linkage half, which binds pristine for any int-carrier
 * site the moment one is emitted.
 */
public final class Wave34ZNarrowIntSiteCheck {
  private Wave34ZNarrowIntSiteCheck() {}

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

  private static final String C_LEAF_SRC =
      """
      #include <stdint.h>
      uint32_t w34z_transform(uint32_t x) { return x * 2654435761u + 1013904223u; }
      int32_t w34z_i32_add(int32_t a, int32_t b) { return (int32_t)((uint32_t)a + (uint32_t)b); }
      uint64_t w34z_mix(uint32_t a, uint64_t b) { return b + (uint64_t)a; }
      uint8_t w34z_u8_not(uint8_t x) { return (uint8_t)(~x); }
      int16_t w34z_i16_neg(int16_t x) { return (int16_t)(-(int32_t)x); }
      void w34z_void_leaf(int32_t x) { (void)x; }
      """;

  private static String findCc() {
    for (String cand : new String[] {"cc", "clang", "gcc"}) {
      for (String dir : System.getenv("PATH").split(java.io.File.pathSeparator)) {
        Path p = Path.of(dir, cand);
        if (Files.isExecutable(p)) {
          return p.toString();
        }
      }
    }
    throw new IllegalStateException("no C compiler on PATH");
  }

  /** Independent Java oracle for w34z_transform (long arithmetic, mod 2^32). */
  private static long transformOracle(long x) {
    return ((x & 0xFFFF_FFFFL) * 2654435761L + 1013904223L) & 0xFFFF_FFFFL;
  }

  public static void main(String[] args) throws Throwable {
    String prevLibs = System.getProperty("ghcjvm.user.libs");
    String prevAllow = System.getProperty("ghcjvm.allowUserFfi");
    try {
      boolean darwin =
          System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("mac");
      Path dir = Files.createTempDirectory("w34z-leaf-");
      Path cSrc = dir.resolve("w34zleaf.c");
      Files.writeString(cSrc, C_LEAF_SRC);
      Path dylib = dir.resolve(darwin ? "libw34zleaf.dylib" : "libw34zleaf.so");
      List<String> cmd = new ArrayList<>();
      cmd.add(findCc());
      if (darwin) {
        cmd.addAll(List.of("-dynamiclib", "-O2", "-o", dylib.toString(), cSrc.toString()));
      } else {
        cmd.addAll(List.of("-shared", "-fPIC", "-O2", "-o", dylib.toString(), cSrc.toString()));
      }
      Process proc = new ProcessBuilder(cmd).redirectErrorStream(true).start();
      String out = new String(proc.getInputStream().readAllBytes());
      int rc = proc.waitFor();
      check("w34z-leaf-compiled", rc == 0, out);
      if (rc != 0) {
        report();
        return;
      }
      System.setProperty("ghcjvm.user.libs", dylib.toString());
      System.setProperty("ghcjvm.allowUserFfi", "true");

      positivePristine32();
      positiveAgreement32();
      positivePristineMixed();
      positiveVoidIntSite();
      positiveErrnoPreserved();
      negativeNarrowKeepsLong();
      negativeMissingRefuses();
    } finally {
      if (prevLibs == null) {
        System.clearProperty("ghcjvm.user.libs");
      } else {
        System.setProperty("ghcjvm.user.libs", prevLibs);
      }
      if (prevAllow == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevAllow);
      }
    }
    report();
  }

  private static void report() {
    if (!FAILURES.isEmpty()) {
      System.out.println("Wave34ZNarrowIntSiteCheck FAILURES: " + FAILURES);
      System.exit(1);
    }
    System.out.println("Wave34ZNarrowIntSiteCheck ok (" + passed + " checks)");
  }

  // ---------------------------------------------------------- (+) legs

  private static void positivePristine32() throws Throwable {
    Object plan = MallocOps.resolveDowncallPlan("w34z_transform", "word32->word32");
    check("w34z-plan-resolves", plan != null, "null plan");
    check("w34z-transform-verified-leaf", MallocOps.planIsVerifiedLeaf(plan), "not verified");
    MethodHandle pristine =
        MallocOps.planExactLeafHandle(plan, MethodType.methodType(int.class, int.class));
    check("w34z-pristine-int-int", pristine != null, "no exact (int)int handle");
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite site =
        FfiDowncallBootstrap.bootstrapPlan1(
            lookup, "w34z_transform", MethodType.methodType(int.class, int.class),
            "word32->word32");
    check("w34z-site-constant", site instanceof ConstantCallSite, site.getClass().getName());
    check(
        "w34z-site-is-pristine",
        site.getTarget() == pristine,
        "linked " + site.getTarget() + " is not the pristine handle");
    Object longPlan = MallocOps.planLeafHandle(plan, 1);
    check(
        "w34z-site-not-adapted-long",
        site.getTarget() != longPlan,
        "linked target is the adapted long-lane handle");
  }

  private static void positiveAgreement32() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite intSite =
        FfiDowncallBootstrap.bootstrapPlan1(
            lookup, "w34z_transform", MethodType.methodType(int.class, int.class),
            "word32->word32");
    CallSite longSite =
        FfiDowncallBootstrap.bootstrapPlan1(
            lookup, "w34z_transform", MethodType.methodType(long.class, long.class),
            "word32->word32");
    long[] corpus = {0L, 1L, 2L, 0x7FFF_FFFFL, 0x8000_0000L, 0xFFFF_FFFFL, 0xDEAD_BEEFL};
    for (long x : corpus) {
      int narrow = (int) intSite.getTarget().invokeExact((int) x);
      long wide = (long) longSite.getTarget().invokeExact(x);
      long want = transformOracle(x);
      check(
          "w34z-agree-" + Long.toUnsignedString(x),
          Integer.toUnsignedLong(narrow) == want && wide == want,
          "int=" + Integer.toUnsignedLong(narrow) + " long=" + wide + " want=" + want);
    }
    CallSite addSite =
        FfiDowncallBootstrap.bootstrapPlan2(
            lookup,
            "w34z_i32_add",
            MethodType.methodType(int.class, int.class, int.class),
            "int32,int32->int32");
    check(
        "w34z-i32-pristine",
        addSite.getTarget()
            == MallocOps.planExactLeafHandle(
                MallocOps.resolveDowncallPlan("w34z_i32_add", "int32,int32->int32"),
                MethodType.methodType(int.class, int.class, int.class)),
        "i32_add did not bind pristine");
    int[][] pairs = {
      {Integer.MAX_VALUE, 1, Integer.MIN_VALUE},
      {-100, 42, -58},
      {Integer.MIN_VALUE, -1, Integer.MAX_VALUE},
      {0, 0, 0},
    };
    for (int[] t : pairs) {
      int got = (int) addSite.getTarget().invokeExact(t[0], t[1]);
      check("w34z-i32-add-" + t[0] + "+" + t[1], got == t[2], "got=" + got);
    }
  }

  private static void positivePristineMixed() throws Throwable {
    Object plan = MallocOps.resolveDowncallPlan("w34z_mix", "word32,int64->int64");
    check("w34z-mix-plan-resolves", plan != null, "null plan");
    check("w34z-mix-verified-leaf", MallocOps.planIsVerifiedLeaf(plan), "not verified");
    MethodType mixed = MethodType.methodType(long.class, int.class, long.class);
    MethodHandle pristine = MallocOps.planExactLeafHandle(plan, mixed);
    check("w34z-mix-pristine", pristine != null, "no exact (int,long)long handle");
    CallSite site =
        FfiDowncallBootstrap.bootstrapPlan2(
            MethodHandles.lookup(), "w34z_mix", mixed, "word32,int64->int64");
    check("w34z-mix-site-is-pristine", site.getTarget() == pristine, "not pristine");
    long got = (long) site.getTarget().invokeExact((int) 0xFFFF_FFFFL, 10L);
    check("w34z-mix-value", got == 4294967305L, "got=" + got);
  }

  private static void positiveVoidIntSite() throws Throwable {
    CallSite site =
        FfiDowncallBootstrap.bootstrapPlan1(
            MethodHandles.lookup(),
            "w34z_void_leaf",
            MethodType.methodType(void.class, int.class),
            "int32->void");
    DeviceErrno.set(91);
    site.getTarget().invokeExact(12345);
    check("w34z-void-int-site-runs", true, "");
    check("w34z-void-preserves-errno", DeviceErrno.get() == 91, "errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
  }

  private static void positiveErrnoPreserved() throws Throwable {
    CallSite site =
        FfiDowncallBootstrap.bootstrapPlan1(
            MethodHandles.lookup(),
            "w34z_transform",
            MethodType.methodType(int.class, int.class),
            "word32->word32");
    DeviceErrno.set(73);
    long sum = 0L;
    for (int i = 0; i < 10_000; i++) {
      sum += Integer.toUnsignedLong((int) site.getTarget().invokeExact(i));
    }
    long want = 0L;
    for (int i = 0; i < 10_000; i++) {
      want += transformOracle(i);
    }
    check("w34z-10k-sum", sum == want, "sum=" + sum + " want=" + want);
    check("w34z-pristine-skips-errno", DeviceErrno.get() == 73, "errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
  }

  // ---------------------------------------------------------- (-) legs

  private static void negativeNarrowKeepsLong() throws Throwable {
    Object u8plan = MallocOps.resolveDowncallPlan("w34z_u8_not", "word8->word8");
    check("w34z-u8-plan-resolves", u8plan != null, "null plan");
    check(
        "w34z-u8-no-fake-pristine",
        MallocOps.planExactLeafHandle(u8plan, MethodType.methodType(int.class, int.class))
            == null,
        "word8 must not offer a pristine (int)int handle");
    CallSite u8site =
        FfiDowncallBootstrap.bootstrapPlan1(
            MethodHandles.lookup(),
            "w34z_u8_not",
            MethodType.methodType(long.class, long.class),
            "word8->word8");
    check(
        "w34z-u8-binds-masked-long",
        u8site.getTarget() == MallocOps.planLeafHandle(u8plan, 1),
        "word8 did not bind the cached masked handle");
    long u8zero = (long) u8site.getTarget().invokeExact(0L);
    long u8max = (long) u8site.getTarget().invokeExact(0xFFL);
    check("w34z-u8-zero-extends", u8zero == 255L && u8max == 0L, u8zero + "/" + u8max);

    Object i16plan = MallocOps.resolveDowncallPlan("w34z_i16_neg", "int16->int16");
    check("w34z-i16-plan-resolves", i16plan != null, "null plan");
    check(
        "w34z-i16-no-fake-pristine",
        MallocOps.planExactLeafHandle(i16plan, MethodType.methodType(int.class, int.class))
            == null,
        "int16 must not offer a pristine (int)int handle");
    CallSite i16site =
        FfiDowncallBootstrap.bootstrapPlan1(
            MethodHandles.lookup(),
            "w34z_i16_neg",
            MethodType.methodType(long.class, long.class),
            "int16->int16");
    check(
        "w34z-i16-binds-long",
        i16site.getTarget() == MallocOps.planLeafHandle(i16plan, 1),
        "int16 did not bind the cached long handle");
    long neg1 = (long) i16site.getTarget().invokeExact(1L);
    long negMin = (long) i16site.getTarget().invokeExact(-32768L);
    check("w34z-i16-sign-extends", neg1 == -1L && negMin == -32768L, neg1 + "/" + negMin);
  }

  private static void negativeMissingRefuses() throws Throwable {
    CallSite site =
        FfiDowncallBootstrap.bootstrapPlan1(
            MethodHandles.lookup(),
            "w34z_no_such_leaf",
            MethodType.methodType(long.class, long.class),
            "word32->word32");
    try {
      long r = (long) site.getTarget().invokeExact(1L);
      check("w34z-missing-refuses", false, "synthesized result " + r);
    } catch (IllegalStateException e) {
      check(
          "w34z-missing-refuses",
          e.getMessage() != null && e.getMessage().contains("REFUSED"),
          "wrong refusal: " + e.getMessage());
    }
  }
}
