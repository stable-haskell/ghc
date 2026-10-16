// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;

/**
 * Focused checks for {@link SignalInstallOps} (Goal 0028 signal-install facade).
 *
 * <p>Narrow by design: int32-range negatives in both directions for both
 * arguments, mask-shape negatives, int32-edge validation positives, one
 * valid NULL-mask positive, and a frozen-surface pin. No native execution
 * happens here: every positive-shape call runs in the pure profile and must
 * refuse from the delegate ({@code PosixSignalOps install requires the native
 * profile}), proving facade validation passed and the refusal came from the
 * profile, not the argument shape.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <rts-classes>:<rts-test-classes>
 * ghcjvm.rts.SignalInstallOpsCheck}. Exits nonzero on any failure. No
 * {@code --enable-native-access}, no {@code -Dghcjvm.posi.lib}: the pure
 * profile is the point.
 *
 * <p>QUEUED (heavy, held elsewhere — staged, do NOT run from this lane): real
 * native scratch-signal execution of the pinned {@code (2,-5,NULL)} call
 * shape, owned by the integration phase with per-OS scratch signals and exact
 * save/restore (never the SIGINT disposition in this lane):
 *
 * <pre>
 *   cc -dynamiclib -O2 -o /tmp/posixsignal/libposixsignal.dylib \
 *     jvm/rts/native/posix_signal.c
 *   timeout 120 "$JAVA_HOME/bin/java" --enable-native-access=ALL-UNNAMED \
 *     -Dghcjvm.posi.lib=/tmp/posixsignal/libposixsignal.dylib \
 *     -cp "$BUILD_ROOT/jvm/rts:$BUILD_ROOT/jvm/rts-test" \
 *     ghcjvm.rts.SignalInstallNativeCheck
 * </pre>
 */
public final class SignalInstallOpsCheck {
  private SignalInstallOpsCheck() {}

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

  /** Asserts {@code r} throws the facade's own REFUSED naming {@code arg}. */
  private static void expectFacadeRefused(String name, Runnable r, String arg) {
    try {
      r.run();
      check(name, false, "expected REFUSED, returned normally");
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      boolean ok =
          msg != null
              && msg.startsWith("REFUSED")
              && msg.contains("SignalInstallOps")
              && msg.contains(arg);
      check(name, ok, "wrong refusal: " + msg);
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  /**
   * Asserts {@code r} passes facade validation and refuses in the delegate's
   * pure profile (the refusal names the native profile, proving validation
   * passed and the refusal came from the profile, not the shape).
   */
  private static void expectPureProfileRefused(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "expected pure-profile REFUSED, returned normally");
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      boolean ok =
          msg != null && msg.startsWith("REFUSED") && msg.contains("native profile");
      check(name, ok, "wrong refusal: " + msg);
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  private static void sigRange() {
    long minMinus1 = (long) Integer.MIN_VALUE - 1L;
    long maxPlus1 = (long) Integer.MAX_VALUE + 1L;
    Addr mask = Addr.nullAddr();
    expectFacadeRefused(
        "sig.int32-min-minus-1", () -> SignalInstallOps.installNullMask(minMinus1, -5L, mask), "sig");
    expectFacadeRefused(
        "sig.int32-max-plus-1", () -> SignalInstallOps.installNullMask(maxPlus1, -5L, mask), "sig");
    expectFacadeRefused(
        "sig.long-min",
        () -> SignalInstallOps.installNullMask(Long.MIN_VALUE, -5L, mask),
        "sig");
    expectFacadeRefused(
        "sig.long-max",
        () -> SignalInstallOps.installNullMask(Long.MAX_VALUE, -5L, mask),
        "sig");
  }

  private static void spiRange() {
    long minMinus1 = (long) Integer.MIN_VALUE - 1L;
    long maxPlus1 = (long) Integer.MAX_VALUE + 1L;
    Addr mask = Addr.nullAddr();
    expectFacadeRefused(
        "spi.int32-min-minus-1", () -> SignalInstallOps.installNullMask(2L, minMinus1, mask), "spi");
    expectFacadeRefused(
        "spi.int32-max-plus-1", () -> SignalInstallOps.installNullMask(2L, maxPlus1, mask), "spi");
    expectFacadeRefused(
        "spi.long-min",
        () -> SignalInstallOps.installNullMask(2L, Long.MIN_VALUE, mask),
        "spi");
    expectFacadeRefused(
        "spi.long-max",
        () -> SignalInstallOps.installNullMask(2L, Long.MAX_VALUE, mask),
        "spi");
  }

  private static void int32EdgesPassValidation() {
    Addr mask = Addr.nullAddr();
    expectPureProfileRefused(
        "edge.sig-int32-min",
        () -> SignalInstallOps.installNullMask((long) Integer.MIN_VALUE, -5L, mask));
    expectPureProfileRefused(
        "edge.sig-int32-max",
        () -> SignalInstallOps.installNullMask((long) Integer.MAX_VALUE, -5L, mask));
    expectPureProfileRefused(
        "edge.spi-int32-min",
        () -> SignalInstallOps.installNullMask(2L, (long) Integer.MIN_VALUE, mask));
    expectPureProfileRefused(
        "edge.spi-int32-max",
        () -> SignalInstallOps.installNullMask(2L, (long) Integer.MAX_VALUE, mask));
  }

  private static void maskShape() {
    expectFacadeRefused(
        "mask.java-null", () -> SignalInstallOps.installNullMask(2L, -5L, null), "mask");
    expectFacadeRefused(
        "mask.plain-object",
        () -> SignalInstallOps.installNullMask(2L, -5L, new Object()),
        "mask");
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr nativeAddr = Addr.nativeAddr(seg, 0L);
      expectFacadeRefused(
          "mask.native-domain",
          () -> SignalInstallOps.installNullMask(2L, -5L, nativeAddr),
          "mask");
    }
    Addr staticAddr = Addr.staticBytes(new byte[] {'x', 0});
    expectFacadeRefused(
        "mask.static-domain", () -> SignalInstallOps.installNullMask(2L, -5L, staticAddr), "mask");
    expectFacadeRefused(
        "mask.nonzero-pure",
        () -> SignalInstallOps.installNullMask(2L, -5L, Addr.pure(1L)),
        "mask");
    expectFacadeRefused(
        "mask.other-token",
        () -> SignalInstallOps.installNullMask(2L, -5L, Addr.pure(0x5a5a5a5aL)),
        "mask");
  }

  private static void validNullMaskPositive() {
    // Pinned shape (2,-5,NULL): facade validation passes; the pure profile
    // refuses in the delegate before any native contact.
    expectPureProfileRefused(
        "positive.pinned-null-mask",
        () -> SignalInstallOps.installNullMask(2L, -5L, Addr.nullAddr()));
  }

  private static void frozenSurface() {
    Method[] declared = SignalInstallOps.class.getDeclaredMethods();
    boolean single =
        declared.length == 1 && declared[0].getName().equals("installNullMask");
    check("surface.single-method", single, "declared=" + java.util.Arrays.toString(declared));
    if (!single) {
      return;
    }
    Method m = declared[0];
    Class<?>[] params = m.getParameterTypes();
    boolean sig =
        Modifier.isPublic(m.getModifiers())
            && Modifier.isStatic(m.getModifiers())
            && m.getReturnType() == long.class
            && params.length == 3
            && params[0] == long.class
            && params[1] == long.class
            && params[2] == Object.class;
    check("surface.signature", sig, "got=" + m);
  }

  public static void main(String[] args) {
    sigRange();
    spiRange();
    int32EdgesPassValidation();
    maskShape();
    validNullMaskPositive();
    frozenSurface();
    System.out.println("SignalInstallOpsCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + FAILURES);
      System.exit(1);
    }
  }
}
