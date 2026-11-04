// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * F4: {@link MallocOps#invokeForeign} captures the OS thread's {@code
 * errno} in native code immediately after the target returns (JDK 25
 * {@code Linker.Option.captureCallState("errno")}), instead of reading
 * it through a second downcall after returning to the JVM.
 *
 * <p>Ground truth is libc: {@code open} of a missing path fails with
 * {@code ENOENT} (2 on Linux and Darwin), and {@code getpid} never
 * touches {@code errno}. A failing call must publish the native code
 * to {@link DeviceErrno}; an errno-preserving call must leave a seeded
 * cell untouched. Both the fixed-symbol and the {@code <dynamic>}
 * handle shapes are covered.
 */
public final class ErrnoCaptureCheck {
  private ErrnoCaptureCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    FAILURES.clear();
    try {
      fixedSymbolCapturesErrno();
    } catch (Throwable t) {
      check("errno-fixed-ran", false, t.toString());
    }
    try {
      dynamicCapturesErrno();
    } catch (Throwable t) {
      check("errno-dynamic-ran", false, t.toString());
    }
    try {
      preservingCallKeepsSeed();
    } catch (Throwable t) {
      check("errno-preserve-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  /** ENOENT on Linux and Darwin. */
  private static final int ENOENT = 2;

  private static Addr cString(String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    return Addr.nativeAddr(seg, 0);
  }

  private static final String MISSING = "/ghcjvm-definitely-missing-errno-probe/file";

  private static void fixedSymbolCapturesErrno() {
    DeviceErrno.set(DeviceErrno.EIO);
    Object rc = MallocOps.invokeForeign("open", "addr,int32->int32", new Object[] {cString(MISSING), 0});
    check("errno-fixed-rc", rc instanceof Number && ((Number) rc).longValue() == -1L,
        "rc=" + rc);
    check("errno-fixed-captured", DeviceErrno.get() == ENOENT, "errno=" + DeviceErrno.get());
  }

  private static void dynamicCapturesErrno() {
    Addr openPtr = MallocOps.resolveLabel("open");
    check("errno-dynamic-resolved", openPtr != null, "null");
    DeviceErrno.set(DeviceErrno.EIO);
    Object rc = MallocOps.invokeForeign("<dynamic>", "addr,addr,int32->int32",
        new Object[] {openPtr, cString(MISSING), 0});
    check("errno-dynamic-rc", rc instanceof Number && ((Number) rc).longValue() == -1L,
        "rc=" + rc);
    check("errno-dynamic-captured", DeviceErrno.get() == ENOENT, "errno=" + DeviceErrno.get());
  }

  private static void preservingCallKeepsSeed() {
    DeviceErrno.set(DeviceErrno.EBADF);
    Object pid = MallocOps.invokeForeign("getpid", "->int32", new Object[0]);
    check("errno-preserve-pid", pid instanceof Number && ((Number) pid).longValue() > 0,
        "pid=" + pid);
    check("errno-preserve-seed", DeviceErrno.get() == DeviceErrno.EBADF,
        "errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
  }
}
