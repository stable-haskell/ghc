// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.ArrayList;
import java.util.List;

/**
 * W304 triad for terminal/termios/limit/priority/pathconf parity.
 *
 * <p>Regression (failed before the w304 fix):
 * <ul>
 * <li>{@code getpriority}/{@code nice} never cleared thread errno, so
 *   the FFM capture (which copies thread errno after the call) read a
 *   stale errno and a legitimate priority of -1 was misclassified as
 *   an error; {@link PosixPriorityOps#zeroThreadErrno} now performs
 *   the C {@code errno = 0;} idiom via {@code __error}/
 *   {@code __errno_location}.
 * <li>{@code fpathconf}/{@code pathconf} turned the indeterminate
 *   {@code -1} (errno still 0) into a fabricated EINVAL; the thread
 *   errno is now cleared first and the capture published verbatim.
 * <li>{@link DeviceTty#isatty} answered EBADF for every fd &gt; 2
 *   (open /dev/null or pipe included); with the native profile live
 *   it now delegates to the exact libc probe (ENOTTY/EBADF parity).
 * </ul>
 * Positive: termios layout pins (Darwin 72B lflag@24 cc@32; Linux
 * 60B lflag@12 cc@17), tcgetattr ENOTTY-on-pipe / EBADF-on-closed,
 * cfsetispeed/cfgetispeed baud round-trip (Darwin literal rate,
 * Linux encoded B9600), rlimit 16B cur@0/max@8 with RLIM_INFINITY
 * all-bits verbatim, live priority/pathconf successes preserve
 * errno. Negative: bogus baud / bad priority {@code which} / bad
 * pathconf name / bad rlimit resource answer -1 with the kernel
 * errno; short spans refuse REFUSED before any downcall. No real
 * limit or priority is ever changed.
 */
public final class PosixTermW304Check {
  private PosixTermW304Check() {}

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

  private static String refusedMessage(Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      return msg != null && msg.startsWith("REFUSED") ? msg : "WRONG: " + msg;
    } catch (Throwable t) {
      return "WRONG THROWABLE: " + t;
    }
    return null;
  }

  @SuppressWarnings("restricted")
  private static MethodHandle bindCapture(String symbol, FunctionDescriptor desc) {
    for (String candidate : PosixLibcLookup.candidates()) {
      java.lang.foreign.SymbolLookup lookup;
      try {
        lookup = java.lang.foreign.SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(symbol);
      if (found.isPresent()) {
        try {
          return Linker.nativeLinker().downcallHandle(
              found.get(), desc, Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  /** Raw fds for /dev/null, a pipe pair, and a closed fd (via PosixFdOps + FFM pipe). */
  private static final class RawFds implements AutoCloseable {
    int devNull = -1;
    int pipeRead = -1;
    int pipeWrite = -1;
    int closed = -1;

    @SuppressWarnings("restricted")
    RawFds() {
      try (NativeSegment path = new NativeSegment(16)) {
        String s = "/dev/null";
        for (int i = 0; i < s.length(); i++) {
          path.setByte(i, (byte) s.charAt(i));
        }
        path.setByte(s.length(), (byte) 0);
        devNull = PosixFdOps.open(path.addr(0), PosixFdOps.oRdonly(), 0L);
      }
      MethodHandle pipe = bindCapture("pipe",
          FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
      if (pipe != null) {
        try (var arena = Arena.ofConfined()) {
          var fds = arena.allocate(ValueLayout.JAVA_INT, 2);
          var state = arena.allocate(Linker.Option.captureStateLayout());
          if ((int) pipe.invokeExact(state, fds) == 0) {
            pipeRead = fds.get(ValueLayout.JAVA_INT, 0L);
            pipeWrite = fds.get(ValueLayout.JAVA_INT, 4L);
          }
        } catch (Throwable t) {
          throw new IllegalStateException("pipe probe failed: " + t, t);
        }
      }
      // A second /dev/null fd, opened only to be closed (the closed-fd row).
      try (NativeSegment path = new NativeSegment(16)) {
        String s = "/dev/null";
        for (int i = 0; i < s.length(); i++) {
          path.setByte(i, (byte) s.charAt(i));
        }
        path.setByte(s.length(), (byte) 0);
        closed = PosixFdOps.open(path.addr(0), PosixFdOps.oRdonly(), 0L);
      }
      if (closed >= 0) {
        PosixFdOps.close(closed);
      }
    }

    @Override
    public void close() {
      if (pipeRead >= 0) {
        PosixFdOps.close(pipeRead);
      }
      if (pipeWrite >= 0) {
        PosixFdOps.close(pipeWrite);
      }
    }
  }

  public static void main(String[] args) {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    boolean linux = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT)
        .contains("linux");
    try (RawFds raw = new RawFds()) {
      check("regression.raw-fds-opened", raw.devNull >= 2 && raw.pipeRead >= 2,
          "devNull=" + raw.devNull + " pipe=" + raw.pipeRead);
      isattyRows(raw);
      PriorityRows();
      pathConfigRows();
      termiosRows(raw, linux);
      limitRows();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-term-w304-cases " + passed);
  }

  private static void isattyRows(RawFds raw) {
    // Regression: an open /dev/null fd (>2) is ENOTTY in C, not EBADF.
    DeviceErrno.set(4242);
    long nullRc = DeviceTty.isatty(raw.devNull);
    check("regression.isatty-devnull-enotty", nullRc == 0L
        && DeviceErrno.get() == DeviceErrno.ENOTTY,
        "rc=" + nullRc + " errno=" + DeviceErrno.get());
    // Positive: an open pipe read end is ENOTTY; a closed fd is EBADF.
    DeviceErrno.set(4242);
    long pipeRc = DeviceTty.isatty(raw.pipeRead);
    check("positive.isatty-pipe-enotty", pipeRc == 0L
        && DeviceErrno.get() == DeviceErrno.ENOTTY,
        "rc=" + pipeRc + " errno=" + DeviceErrno.get());
    DeviceErrno.set(4242);
    long closedRc = DeviceTty.isatty(raw.closed);
    check("negative.isatty-closed-ebadf", closedRc == 0L
        && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + closedRc + " errno=" + DeviceErrno.get());
    DeviceErrno.set(4242);
    long badRc = DeviceTty.isatty(1_000_000L);
    check("negative.isatty-never-opened-ebadf", badRc == 0L
        && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + badRc + " errno=" + DeviceErrno.get());
    // Stdio consistency under the harness: 1 preserves errno, 0 sets it.
    for (long fd = 0; fd <= 2; fd++) {
      DeviceErrno.set(4242);
      long rc = DeviceTty.isatty(fd);
      boolean ok = rc == 1L
          ? DeviceErrno.get() == 4242
          : rc == 0L && (DeviceErrno.get() == DeviceErrno.ENOTTY
              || DeviceErrno.get() == DeviceErrno.EBADF);
      check("positive.isatty-stdio-" + fd, ok,
          "rc=" + rc + " errno=" + DeviceErrno.get());
    }
  }

  @SuppressWarnings("restricted")
  private static void PriorityRows() {
    // Regression: clear thread errno, then a successful call must
    // capture 0 (before the fix it captured the previous EINVAL).
    MethodHandle gp = bindCapture("getpriority",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
    check("native.getpriority-bound", gp != null, "unbound");
    if (gp != null) {
      var layout = Linker.Option.captureStateLayout();
      try (var arena = Arena.ofConfined()) {
        var state = arena.allocate(layout);
        int bad = (int) gp.invokeExact(state, 999, 0);
        boolean polluted = bad == -1 && state.get(ValueLayout.JAVA_INT, 0L) == 22;
        PosixPriorityOps.zeroThreadErrno("getpriority");
        int good = (int) gp.invokeExact(state, 0, 0);
        int captured = state.get(ValueLayout.JAVA_INT, 0L);
        check("regression.priority-zero-thread-errno", polluted && good >= 0 && captured == 0,
            "bad=" + bad + " good=" + good + " captured=" + captured);
        int bad2 = (int) gp.invokeExact(state, 999, 0);
        PosixPathConfigOps.zeroThreadErrno("fpathconf");
        int good2 = (int) gp.invokeExact(state, 0, 0);
        check("regression.pathconf-zero-thread-errno", good2 >= 0
            && state.get(ValueLayout.JAVA_INT, 0L) == 0,
            "good=" + good2 + " captured=" + state.get(ValueLayout.JAVA_INT, 0L));
      } catch (Throwable t) {
        check("regression.priority-zero-thread-errno", false, String.valueOf(t));
      }
    }
    check("errdisc.legit-minus1-not-error", !PosixPriorityOps.isErrorResult(-1, 0), "");
    check("errdisc.kernel-minus1-is-error",
        PosixPriorityOps.isErrorResult(-1, DeviceErrno.EINVAL), "");
    // Positive/negative live rows (never mutates the host priority).
    DeviceErrno.set(DeviceErrno.EBADF);
    int prio = PosixPriorityOps.getpriority(0, 0);
    check("positive.getpriority-self", prio >= -20 && prio <= 19
        && DeviceErrno.get() == DeviceErrno.EBADF,
        "prio=" + prio + " errno=" + DeviceErrno.get());
    DeviceErrno.set(DeviceErrno.EBADF);
    int badGet = PosixPriorityOps.getpriority(999, 0);
    check("negative.getpriority-bad-which", badGet == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL,
        "rc=" + badGet + " errno=" + DeviceErrno.get());
    DeviceErrno.set(DeviceErrno.EBADF);
    int badSet = PosixPriorityOps.setpriority(999, 0, 0);
    check("negative.setpriority-bad-which", badSet == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL,
        "rc=" + badSet + " errno=" + DeviceErrno.get());
    check("positive.priority-unchanged",
        PosixPriorityOps.getpriority(0, 0) == prio, "before=" + prio);
  }

  private static int pcNameMax() {
    try (NativeSegment seg = new NativeSegment(8)) {
      seg.setByte(0, (byte) '.');
      seg.setByte(1, (byte) 0);
      for (int name = 0; name < 16; name++) {
        if (PosixPathConfigOps.pathconf(seg.addr(0), name) > 0) {
          return name;
        }
      }
    }
    return -1;
  }

  private static void pathConfigRows() {
    int nameMax = pcNameMax();
    check("positive.pathconf-name-found", nameMax >= 0, "nameMax=" + nameMax);
    if (nameMax < 0) {
      return;
    }
    try (NativeSegment seg = new NativeSegment(16)) {
      seg.setByte(0, (byte) '.');
      seg.setByte(1, (byte) 0);
      DeviceErrno.set(DeviceErrno.EBADF);
      long ok = PosixPathConfigOps.pathconf(seg.addr(0), nameMax);
      check("positive.pathconf-dot", ok > 0 && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + ok + " errno=" + DeviceErrno.get());
      DeviceErrno.set(DeviceErrno.EBADF);
      check("negative.pathconf-bogus-name",
          PosixPathConfigOps.pathconf(seg.addr(0), Integer.MAX_VALUE) == -1L
              && DeviceErrno.get() == DeviceErrno.EINVAL,
          "errno=" + DeviceErrno.get());
      DeviceErrno.set(DeviceErrno.EBADF);
      check("negative.fpathconf-bad-fd",
          PosixPathConfigOps.fpathconf(-1, nameMax) == -1L
              && DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      DeviceErrno.set(7);
      String msg = refusedMessage(() -> PosixPathConfigOps.pathconf(null, nameMax));
      check("negative.pathconf-null-refused", msg != null && msg.contains("null Addr")
          && DeviceErrno.get() == 7, String.valueOf(msg));
    }
  }

  private static void termiosRows(RawFds raw, boolean linux) {
    check("positive.termios-layout-names",
        PosixTermOps.layoutNameFor("Darwin", "aarch64").equals("darwin64")
            && PosixTermOps.layoutNameFor("Linux", "x86_64").equals("linux-x86_64")
            && PosixTermOps.layoutNameFor("Linux", "aarch64").equals("linux-aarch64"),
        PosixTermOps.layoutName());
    boolean hostDarwin = PosixTermOps.layoutName().equals("darwin64");
    boolean hostPins = hostDarwin
        ? PosixTermOps.termiosSize() == 72 && PosixTermOps.lflagOff() == 24
            && PosixTermOps.lflagWidth() == 8 && PosixTermOps.ccOff() == 32
            && PosixTermOps.ccLen() == 20
        : PosixTermOps.termiosSize() == 60 && PosixTermOps.lflagOff() == 12
            && PosixTermOps.lflagWidth() == 4 && PosixTermOps.ccOff() == 17
            && PosixTermOps.ccLen() == 32;
    check("positive.termios-layout-host-pins", hostPins, PosixTermOps.layoutName());
    // tcgetattr: pipe is ENOTTY, a closed fd is EBADF (errno verbatim).
    try (NativeSegment tios = new NativeSegment(72)) {
      DeviceErrno.set(4242);
      int pipeRc = PosixTermOps.tcgetattr(raw.pipeRead, tios.addr(0));
      check("positive.tcgetattr-pipe-enotty", pipeRc == -1
          && DeviceErrno.get() == DeviceErrno.ENOTTY,
          "rc=" + pipeRc + " errno=" + DeviceErrno.get());
      DeviceErrno.set(4242);
      int closedRc = PosixTermOps.tcgetattr(raw.closed, tios.addr(0));
      check("negative.tcgetattr-closed-ebadf", closedRc == -1
          && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + closedRc + " errno=" + DeviceErrno.get());
      DeviceErrno.set(7);
      String msg = refusedMessage(() -> PosixTermOps.tcgetattr(raw.pipeRead, null));
      check("negative.tcgetattr-null-refused", msg != null && DeviceErrno.get() == 7,
          String.valueOf(msg));
    }
    // Baud round-trip: Darwin speed_t is the literal rate; Linux is
    // the encoded B9600 constant (0010015 octal = 13). Verbatim either way.
    long b9600 = linux ? 13L : 9600L;
    try (NativeSegment tios = new NativeSegment(72)) {
      DeviceErrno.set(4242);
      int setRc = TermiosSpeedOps.cfsetispeed(tios.addr(0), b9600);
      long got = TermiosSpeedOps.cfgetispeed(tios.addr(0));
      check("positive.baud-roundtrip-b9600", setRc == 0 && got == b9600
          && DeviceErrno.get() == 4242,
          "setRc=" + setRc + " got=" + got + " errno=" + DeviceErrno.get());
      DeviceErrno.set(4242);
      int bogusRc = TermiosSpeedOps.cfsetospeed(tios.addr(0), 999_999L);
      if (linux) {
        check("negative.baud-bogus-einval", bogusRc == -1
            && DeviceErrno.get() == DeviceErrno.EINVAL,
            "rc=" + bogusRc + " errno=" + DeviceErrno.get());
      } else {
        // Darwin cfsetospeed stores an unknown rate verbatim (no
        // EINVAL); the round-trip must read it back unchanged.
        long bogusGot = TermiosSpeedOps.cfgetospeed(tios.addr(0));
        check("positive.baud-bogus-verbatim-darwin", bogusRc == 0 && bogusGot == 999_999L,
            "rc=" + bogusRc + " got=" + bogusGot);
      }
      String msg = refusedMessage(() -> TermiosSpeedOps.cfgetispeed(null));
      check("negative.cfgetispeed-null-refused", msg != null, String.valueOf(msg));
    }
  }

  private static void limitRows() {
    var darwin = PosixLimitOps.layoutFor("Darwin", "aarch64");
    var linux = PosixLimitOps.layoutFor("Linux", "x86_64");
    check("positive.rlimit-layout-pins", darwin.rlimSize == 16 && darwin.curOffset == 0
        && darwin.maxOffset == 8 && linux.rlimSize == 16 && linux.curOffset == 0
        && linux.maxOffset == 8, darwin.name + "/" + linux.name);
    int valid = -1;
    try (NativeSegment probe = new NativeSegment(16)) {
      for (int r = 0; r < 32 && valid < 0; r++) {
        if (PosixLimitOps.getrlimit(r, probe.addr(0)) == 0) {
          valid = r;
        }
      }
    }
    check("positive.getrlimit-valid-resource", valid >= 0, "valid=" + valid);
    if (valid < 0) {
      return;
    }
    try (NativeSegment seg = new NativeSegment(48)) {
      for (int i = 0; i < 48; i++) {
        seg.setByte(i, (byte) 0x5a);
      }
      DeviceErrno.set(4242);
      int rc = PosixLimitOps.getrlimit(valid, seg.addr(16));
      long cur = seg.getLong(16);
      long max = seg.getLong(24);
      boolean head = true;
      boolean tail = true;
      for (int i = 0; i < 16; i++) {
        head &= seg.getByte(i) == (byte) 0x5a;
      }
      for (int i = 32; i < 48; i++) {
        tail &= seg.getByte(i) == (byte) 0x5a;
      }
      // cur <= max unsigned, or max is RLIM_INFINITY (all bits set, -1L).
      boolean sane = max == -1L || Long.compareUnsigned(cur, max) <= 0;
      check("positive.getrlimit-fills-16b", rc == 0 && head && tail && sane
          && DeviceErrno.get() == 4242,
          "rc=" + rc + " cur=" + cur + " max=" + max + " errno=" + DeviceErrno.get());
      for (int i = 0; i < 16; i++) {
        seg.setByte(i, (byte) 0x33);
      }
      DeviceErrno.set(7);
      int src = PosixLimitOps.setrlimit(-1, seg.addr(0));
      check("negative.setrlimit-bad-resource-einval", src == -1
          && DeviceErrno.get() == DeviceErrno.EINVAL
          && seg.getLong(0) == 0x3333333333333333L,
          "rc=" + src + " errno=" + DeviceErrno.get());
      int validResource = valid;
      String msg = refusedMessage(() -> PosixLimitOps.getrlimit(validResource, null));
      check("negative.getrlimit-null-refused", msg != null && msg.contains("null Addr"),
          String.valueOf(msg));
    }
  }
}

