// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.TimeUnit;

/** Focused subprocess checks for the private libc stdio lane. */
public final class LibcStdioCheck {
  private LibcStdioCheck() {}

  private record Child(byte[] stdout, byte[] stderr) {}

  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    passed++;
  }

  private static void expectRefused(String name, Runnable action, String detail) {
    try {
      action.run();
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().startsWith("REFUSED"),
          detail + " got " + e);
      return;
    }
    throw new AssertionError(name + ": expected REFUSED");
  }

  private static Child runChild(String mode, boolean nativeAccess) throws Exception {
    String java = System.getProperty("java.home") + "/bin/java";
    String classPath = System.getProperty("java.class.path");
    List<String> argv = new ArrayList<>(List.of(java, "-Xmx256m", "-XX:ActiveProcessorCount=4"));
    if (nativeAccess) {
      argv.add("--enable-native-access=ALL-UNNAMED");
    }
    argv.addAll(List.of("-cp", classPath, LibcStdioCheck.class.getName(), mode));
    ProcessBuilder builder = new ProcessBuilder(argv);
    builder.environment().remove("JAVA_TOOL_OPTIONS");
    builder.environment().remove("JDK_JAVA_OPTIONS");
    builder.environment().remove("_JAVA_OPTIONS");
    Process process = builder.start();
    boolean exited = false;
    try {
      exited = process.waitFor(30, TimeUnit.SECONDS);
      if (!exited) {
        process.destroy();
        if (!process.waitFor(2, TimeUnit.SECONDS)) {
          process.destroyForcibly();
          process.waitFor(2, TimeUnit.SECONDS);
        }
      }
      byte[] stdout = process.getInputStream().readAllBytes();
      byte[] stderr = process.getErrorStream().readAllBytes();
      check("child." + mode + ".exit", exited && process.exitValue() == 0,
          "exited=" + exited + " status=" + (exited ? process.exitValue() : "running")
              + " stderr=" + new String(stderr, StandardCharsets.UTF_8));
      return new Child(stdout, stderr);
    } finally {
      if (process.isAlive()) {
        process.destroyForcibly();
        process.waitFor(2, TimeUnit.SECONDS);
      }
    }
  }

  private static void pureChild() {
    check("pure.initial", !PosixFdOps.isNativeProfile() && !LibcStdioOps.isNativeProfile(),
        "a native profile was already selected");
    DeviceErrno.set(DeviceErrno.EIO);
    expectRefused("pure.posix-no-grant", PosixFdOps::selectNativeProfile,
        "native access must be denied without a grant");
    expectRefused("pure.putchar", () -> LibcStdioOps.putchar(65L), "putchar must refuse");
    expectRefused("pure.flush", LibcStdioOps::flushAllForProcessExit,
        "flush must refuse in the pure profile");
    expectRefused("pure.select-before-posix", LibcStdioOps::selectNativeProfile,
        "stdio selection must require PosixFdOps first");
    check("pure.stays-unselected",
        !PosixFdOps.isNativeProfile() && !LibcStdioOps.isNativeProfile(),
        "a failed selection published a binding");
    check("pure.errno-preserved", DeviceErrno.get() == DeviceErrno.EIO,
        "refusal changed DeviceErrno to " + DeviceErrno.get());
    System.err.println("pure-no-grant-ok");
  }

  private static void selectNative() {
    PosixFdOps.selectNativeProfile();
    check("native.posix-selected", PosixFdOps.isNativeProfile(), "POSIX binding absent");
    LibcStdioOps.selectNativeProfile();
    LibcStdioOps.selectNativeProfile();
    check("native.stdio-selected", LibcStdioOps.isNativeProfile(), "stdio binding absent");
  }

  private static void nativeBytesChild() {
    check("native.initial", !PosixFdOps.isNativeProfile() && !LibcStdioOps.isNativeProfile(),
        "child inherited a selected profile");
    DeviceErrno.set(73);
    expectRefused("native.order", LibcStdioOps::selectNativeProfile,
        "stdio selection must refuse before POSIX selection");
    check("native.order-errno", DeviceErrno.get() == 73, "errno changed on selection refusal");
    selectNative();

    expectRefused("native.range-low", () -> LibcStdioOps.putchar(-129L),
        "below-range input must refuse");
    expectRefused("native.range-high", () -> LibcStdioOps.putchar(128L),
        "above-range input must refuse");
    check("native.range-errno", DeviceErrno.get() == 73,
        "range refusal changed errno to " + DeviceErrno.get());

    int zero = LibcStdioOps.putchar(0L);
    int low = LibcStdioOps.putchar(-128L);
    int minusOne = LibcStdioOps.putchar(-1L);
    int high = LibcStdioOps.putchar(127L);
    check("native.full-int-results",
        zero == 0 && low == 128 && minusOne == 255 && high == 127,
        "results=" + zero + "," + low + "," + minusOne + "," + high);
    check("native.success-errno", DeviceErrno.get() == 73,
        "successful putchar changed errno to " + DeviceErrno.get());
    int flush = LibcStdioOps.flushAllForProcessExit();
    check("native.flush-result", flush == 0, "fflush(NULL) returned " + flush);
    check("native.flush-errno", DeviceErrno.get() == 73,
        "flush changed DeviceErrno to " + DeviceErrno.get());
    int close = PosixFdOps.close(1L);
    check("native.close-stdout-after-flush", close == 0,
        "close(1) returned " + close);
    System.err.println("native-bytes-ok");
  }

  /**
   * A buffered stream may accept several putchar calls after fd 1 closes.
   * Keep calling until its buffer reaches the failed write; do not assume
   * the first call reports EOF.
   */
  private static void nativeEofChild() {
    selectNative();
    DeviceErrno.set(73);
    int close = PosixFdOps.close(1L);
    check("eof.close-child-stdout", close == 0, "close(1) returned " + close);
    int writes = 0;
    boolean sawEof = false;
    while (writes < 1_048_576) {
      int result = LibcStdioOps.putchar(65L);
      if (result == -1) {
        sawEof = true;
        break;
      }
      if (result != 65) {
        throw new AssertionError("putchar returned " + result + " before EOF");
      }
      writes++;
    }
    check("eof.eventually-reports", sawEof,
        "no EOF after " + writes + " buffered writes");
    check("eof.errno", DeviceErrno.get() == DeviceErrno.EBADF,
        "expected captured EBADF, got " + DeviceErrno.get());
    System.err.println("native-eof-ok buffered=" + writes);
  }

  public static void main(String[] args) throws Exception {
    if (args.length > 0) {
      switch (args[0]) {
        case "--pure" -> pureChild();
        case "--native-bytes" -> nativeBytesChild();
        case "--native-eof" -> nativeEofChild();
        default -> throw new IllegalArgumentException("unknown mode: " + args[0]);
      }
      return;
    }

    Child pure = runChild("--pure", false);
    check("pure.stdout-empty", pure.stdout().length == 0,
        Arrays.toString(pure.stdout()));
    check("pure.stderr-marker",
        new String(pure.stderr(), StandardCharsets.UTF_8).contains("pure-no-grant-ok"),
        new String(pure.stderr(), StandardCharsets.UTF_8));

    Child bytes = runChild("--native-bytes", true);
    check("native.stdout-exact",
        Arrays.equals(bytes.stdout(), new byte[] {0, (byte) 0x80, (byte) 0xff, (byte) 0x7f}),
        Arrays.toString(bytes.stdout()));
    check("native.stderr-marker",
        new String(bytes.stderr(), StandardCharsets.UTF_8).contains("native-bytes-ok"),
        new String(bytes.stderr(), StandardCharsets.UTF_8));

    Child eof = runChild("--native-eof", true);
    check("eof.stdout-empty", eof.stdout().length == 0, Arrays.toString(eof.stdout()));
    check("eof.stderr-marker",
        new String(eof.stderr(), StandardCharsets.UTF_8).contains("native-eof-ok buffered="),
        new String(eof.stderr(), StandardCharsets.UTF_8));

    System.out.println("libc-stdio-cases " + passed);
  }
}
