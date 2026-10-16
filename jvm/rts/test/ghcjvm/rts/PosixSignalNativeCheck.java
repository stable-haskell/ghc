// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Direct FFM regression against the built {@code libposixsignal} (Goal
 * 0028): binds the library a second time, independently of {@link
 * PosixSignalOps}, and exercises the whole C surface — ABI version,
 * install/describe/restore on scratch signals (DFL/IGN/HAN/RST roundtrips
 * with kind, flags, and mask-emptiness readback), the deterministic
 * installed-but-restore-failed injected probe, mask-snapshot
 * determinism, the async counters, and every invalid-argument refusal
 * ({@code EINVAL} range/spi/fd/NULL, {@code ERANGE} short snapshot).
 *
 * <p>ABSOLUTELY NO real signal delivery happens here: no {@code kill}, no
 * {@code raise}, no self-delivery. Scratch-signal dispositions are saved
 * and restored exactly. The check's OWN scratch pipe (never the facility
 * pipe) supplies HAN write fds: its write end is {@code O_NONBLOCK},
 * configured AND read-back verified, and BOTH fds are retained until this
 * owned JVM exits after any handler publication. The nonblocking +
 * process-lifetime preconditions bind install-only tests exactly as they
 * bind delivery tests (see {@code posi_install} in posix_signal.h): no
 * "this process never delivers" excuse weakens them, and the fds are never
 * closed here. The pinned {@code SIGINT} disposition is never touched (it
 * is only read once, as evidence for the JDK dispatch record).
 *
 * <p>Run (pre-wiring seam: the just-built library path): {@code timeout 300
 * java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -Dghcjvm.posi.lib=/tmp/sig-native/libposixsignal.dylib -cp <classes>
 * ghcjvm.rts.PosixSignalNativeCheck}. Exits nonzero on any failure. Runs in
 * its own JVM.
 */
public final class PosixSignalNativeCheck {
  private PosixSignalNativeCheck() {}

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

  private static final boolean DARWIN =
      System.getProperty("os.name", "").startsWith("Mac");

  /** Invalid argument, 22 on both profiles (POSIX). */
  private static final int EINVAL = 22;

  /** Range error, 34 on both profiles (POSIX). */
  private static final int ERANGE = 34;

  private static final int SIGINT = 2;
  private static final int SIGURG = DARWIN ? 16 : 23;
  private static final int SIGWINCH = 28;
  private static final int SIGKILL = 9;
  private static final int SIGSEGV = 11;

  /** SA_SIGINFO: 0x40 Darwin FACT (SDK sys/signal.h), 0x4 Linux RECORDED. */
  private static final int SA_SIGINFO = DARWIN ? 0x40 : 0x4;

  /**
   * RST readback on sigaction-get: Darwin reports SA_SIGINFO only (0x40) —
   * XNU synthesizes get-flags without SA_RESETHAND (the set path arms the
   * internal ps_sigreset bit, which delivery honors by resetting to DFL);
   * Linux reports the stored word verbatim (0x80000004 RECORDED). One-shot
   * arming is delivery-proven only (integration phase, owned children).
   */
  private static final int SA_RST_OBSERVED = DARWIN ? 0x40 : 0x80000004;

  /** Expected mask-bitmap length: NSIG, 32 Darwin FACT, 65 Linux RECORDED. */
  private static final int NSIG = DARWIN ? 32 : 65;

  private static final int DFL = SignalHandlerStore.STG_SIG_DFL;
  private static final int IGN = SignalHandlerStore.STG_SIG_IGN;
  private static final int HAN = SignalHandlerStore.STG_SIG_HAN;
  private static final int RST = SignalHandlerStore.STG_SIG_RST;

  // Own direct binding (independent of PosixSignalOps; only the sysprop
  // NAME seam is shared, as a compile-time constant with no class init).
  private static MethodHandle cAbiVersion;
  private static MethodHandle cInstall;
  private static MethodHandle cRestore;
  private static MethodHandle cDescribe;
  private static MethodHandle cMaskSnapshot;
  private static MethodHandle cLostEagain;
  private static MethodHandle cLostError;
  private static MethodHandle cInject;
  private static MethodHandle cPipe;
  private static MethodHandle cFcntlGet;
  private static MethodHandle cFcntlSet;
  private static MemoryLayout errnoLayout;
  private static int lastErrno;

  /** {@code fcntl} commands, 3/4 on every profile (POSIX). */
  private static final int F_GETFL = 3;
  private static final int F_SETFL = 4;

  /**
   * The only OS pin: {@code O_NONBLOCK} ({@code 0x4} Darwin FACT, {@code
   * 04000} Linux RECORDED). Anything else refuses. Proved on the host by
   * the read-back verification on the scratch write end.
   */
  private static int oNonblock() {
    if (DARWIN) {
      return 0x4;
    }
    if (System.getProperty("os.name", "").equals("Linux")) {
      return 04000;
    }
    throw new IllegalStateException(
        "REFUSED: PosixSignalNativeCheck unknown os.name '"
            + System.getProperty("os.name", "") + "': no O_NONBLOCK pinned");
  }

  @SuppressWarnings("restricted")
  private static void bindDirect() {
    String sigloPath = System.getProperty(PosixSignalOps.LIB_PROPERTY, "");
    if (sigloPath.isEmpty()) {
      throw new IllegalStateException(
          "REFUSED: PosixSignalNativeCheck needs -D" + PosixSignalOps.LIB_PROPERTY
              + "=<absolute libposixsignal path>");
    }
    Linker linker = Linker.nativeLinker();
    errnoLayout = Linker.Option.captureStateLayout();
    SymbolLookup siglo;
    try {
      siglo = SymbolLookup.libraryLookup(sigloPath, Arena.global());
    } catch (RuntimeException e) {
      throw new IllegalStateException("cannot load " + sigloPath + ": " + e, e);
    }
    SymbolLookup libc = null;
    RuntimeException last = null;
    for (String candidate : PosixSignalOps.LIBRARY_CANDIDATES) {
      try {
        SymbolLookup lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        if (lookup.find("pipe").isPresent() && lookup.find("fcntl").isPresent()) {
          libc = lookup;
          break;
        }
      } catch (RuntimeException e) {
        last = e;
      }
    }
    if (libc == null) {
      throw new IllegalStateException(
          "no frozen libc candidate provided pipe+fcntl" + (last == null ? "" : ": " + last),
          last);
    }
    cAbiVersion = link(linker, siglo, "posi_abi_version",
        FunctionDescriptor.of(ValueLayout.JAVA_INT));
    cInstall = link(linker, siglo, "posi_install",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
            ValueLayout.JAVA_INT));
    cRestore = link(linker, siglo, "posi_restore",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
            ValueLayout.JAVA_INT));
    cDescribe = link(linker, siglo, "posi_describe",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.ADDRESS, ValueLayout.ADDRESS));
    cMaskSnapshot = link(linker, siglo, "posi_mask_snapshot",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT,
            ValueLayout.ADDRESS));
    cLostEagain = link(linker, siglo, "posi_lost_eagain",
        FunctionDescriptor.of(ValueLayout.JAVA_LONG));
    cLostError = link(linker, siglo, "posi_lost_error",
        FunctionDescriptor.of(ValueLayout.JAVA_LONG));
    cPipe = link(linker, libc, "pipe",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
    // fcntl is variadic: both arities link with firstVariadicArg(2) (a
    // fixed-descriptor linkage delivers garbage varargs on Darwin/arm64;
    // the variadic linkage round-trips exactly).
    cFcntlGet = linkVariadic(linker, libc, "fcntl",
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
    cFcntlSet = linkVariadic(linker, libc, "fcntl",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
            ValueLayout.JAVA_INT));
    cInject = link(linker, siglo, "posi_inject_restore_fail_once",
        FunctionDescriptor.of(ValueLayout.JAVA_INT));
  }

  @SuppressWarnings("restricted")
  private static MethodHandle link(
      Linker linker, SymbolLookup lookup, String name, FunctionDescriptor descriptor) {
    MemorySegment addr =
        lookup
            .find(name)
            .orElseThrow(() -> new IllegalStateException("missing symbol " + name));
    return linker.downcallHandle(addr, descriptor, Linker.Option.captureCallState("errno"));
  }

  @SuppressWarnings("restricted")
  private static MethodHandle linkVariadic(
      Linker linker, SymbolLookup lookup, String name, FunctionDescriptor descriptor) {
    MemorySegment addr =
        lookup
            .find(name)
            .orElseThrow(() -> new IllegalStateException("missing symbol " + name));
    return linker.downcallHandle(addr, descriptor, Linker.Option.captureCallState("errno"),
        Linker.Option.firstVariadicArg(2));
  }

  private static final class Disp {
    final int kind;
    final int flags;
    final int maskEmpty;

    Disp(int kind, int flags, int maskEmpty) {
      this.kind = kind;
      this.flags = flags;
      this.maskEmpty = maskEmpty;
    }

    boolean sameAs(Disp other) {
      return kind == other.kind && flags == other.flags && maskEmpty == other.maskEmpty;
    }

    @Override
    public String toString() {
      return "kind=" + kind + " flags=" + flags + " maskEmpty=" + maskEmpty;
    }
  }

  private static int install(int sig, int spi, int writeFd) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      int rc = (int) cInstall.invokeExact(state, sig, spi, writeFd);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct install failed: " + t, t);
    }
  }

  private static int restore(int sig, int kind, int flags) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      int rc = (int) cRestore.invokeExact(state, sig, kind, flags);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct restore failed: " + t, t);
    }
  }

  private static Disp describe(int sig) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      MemorySegment kind = arena.allocate(ValueLayout.JAVA_INT);
      MemorySegment flags = arena.allocate(ValueLayout.JAVA_INT);
      MemorySegment empty = arena.allocate(ValueLayout.JAVA_INT);
      int rc = (int) cDescribe.invokeExact(state, sig, kind, flags, empty);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      if (rc != 0) {
        throw new IllegalStateException("direct describe failed, errno=" + lastErrno);
      }
      return new Disp(kind.get(ValueLayout.JAVA_INT, 0), flags.get(ValueLayout.JAVA_INT, 0),
          empty.get(ValueLayout.JAVA_INT, 0));
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct describe failed: " + t, t);
    }
  }

  private static byte[] maskSnapshot() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      MemorySegment out = arena.allocate(128);
      out.fill((byte) 0);
      MemorySegment len = arena.allocate(ValueLayout.JAVA_INT);
      int rc = (int) cMaskSnapshot.invokeExact(state, out, 128, len);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      if (rc != 0) {
        throw new IllegalStateException("direct maskSnapshot failed, errno=" + lastErrno);
      }
      int n = len.get(ValueLayout.JAVA_INT, 0);
      return out.asSlice(0, n).toArray(ValueLayout.JAVA_BYTE);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct maskSnapshot failed: " + t, t);
    }
  }

  private static long counter(MethodHandle h) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      long v = (long) h.invokeExact(state);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      return v;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct counter failed: " + t, t);
    }
  }

  private static int[] ownPipe() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      MemorySegment fds = arena.allocate(8);
      fds.fill((byte) 0);
      int rc = (int) cPipe.invokeExact(state, fds);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      if (rc != 0) {
        throw new IllegalStateException("direct pipe failed, errno=" + lastErrno);
      }
      return new int[] {
        fds.get(ValueLayout.JAVA_INT, 0), fds.get(ValueLayout.JAVA_INT, 4),
      };
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct pipe failed: " + t, t);
    }
  }

  private static int fcntlGet(int fd) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      int rc = (int) cFcntlGet.invokeExact(state, fd, F_GETFL);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct fcntl-get failed: " + t, t);
    }
  }

  private static int fcntlSet(int fd, int flags) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      int rc = (int) cFcntlSet.invokeExact(state, fd, F_SETFL, flags);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct fcntl-set failed: " + t, t);
    }
  }

  private static void armInjectRestoreFail() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      int rc = (int) cInject.invokeExact(state);
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      if (rc != 0) {
        throw new IllegalStateException("direct inject arm failed, rc=" + rc);
      }
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct inject arm failed: " + t, t);
    }
  }

  private static Disp savedUrg;
  private static Disp savedWinch;
  private static int[] scratchPipe;

  public static void main(String[] args) {
    try {
      bindDirect();
      printProvenance();
      phaseVersion();
      phaseRoundtrips();
      phaseInjectedRestoreFail();
      phaseSnapshot();
      phaseInvalid();
      phaseRestore();
    } catch (Throwable t) {
      check("no unexpected throwable", false, String.valueOf(t));
    } finally {
      bestEffortRestore();
    }
    System.out.println(
        "PosixSignalNativeCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  /** Prints the bound path, sha256, and ABI (evidence for the wiring record; not a gate). */
  private static void printProvenance() {
    String sigloPath = System.getProperty(PosixSignalOps.LIB_PROPERTY, "");
    System.out.println("siglo path: " + sigloPath);
    try {
      byte[] bytes = Files.readAllBytes(Path.of(sigloPath));
      byte[] digest = MessageDigest.getInstance("SHA-256").digest(bytes);
      StringBuilder hex = new StringBuilder();
      for (byte b : digest) {
        hex.append(String.format("%02x", b));
      }
      System.out.println("siglo sha256: " + hex);
    } catch (Throwable t) {
      check("siglo bytes readable", false, String.valueOf(t));
    }
  }

  private static void phaseVersion() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      int abi = (int) cAbiVersion.invokeExact(state);
      check("ABI version 1", abi == 1, "abi=" + abi);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("direct abi_version failed: " + t, t);
    }
    check("lost_eagain zero", counter(cLostEagain) == 0, "drops?");
    check("lost_error zero", counter(cLostError) == 0, "errors?");
    // JVM-foreign classifier evidence (read-only): SEGV is owned by the
    // HotSpot crash/stack-overflow machinery on a stock launcher.
    Disp segv = describe(SIGSEGV);
    check("SEGV classifies OTHER (JVM-owned)", segv.kind == PosixSignalOps.KIND_OTHER,
        segv.toString());
    System.out.println("observed SIGINT (read-only, not asserted): "
        + describe(SIGINT));
  }

  private static void phaseRoundtrips() {
    savedUrg = describe(SIGURG);
    savedWinch = describe(SIGWINCH);
    check("URG original DFL", savedUrg.kind == PosixSignalOps.KIND_DFL, savedUrg.toString());
    check("URG original mask empty", savedUrg.maskEmpty == 1, savedUrg.toString());
    check("WINCH original DFL",
        savedWinch.kind == PosixSignalOps.KIND_DFL, savedWinch.toString());
    check("WINCH original mask empty", savedWinch.maskEmpty == 1, savedWinch.toString());

    scratchPipe = ownPipe();
    int wfd = scratchPipe[1];
    check("scratch pipe valid",
        scratchPipe[0] >= 0 && wfd >= 0 && scratchPipe[0] != wfd,
        "fds=" + scratchPipe[0] + "," + wfd);

    // Nonblocking precondition: configure O_NONBLOCK on the scratch write
    // end AND verify the bit by reading the flags back (fail closed
    // loudly, exactly like the facility pipe).
    int nonblock = oNonblock();
    int before = fcntlGet(wfd);
    check("scratch fcntl F_GETFL rc valid", before >= 0, "errno=" + lastErrno);
    check("scratch fcntl F_SETFL rc 0",
        fcntlSet(wfd, before | nonblock) == 0, "errno=" + lastErrno);
    int after = fcntlGet(wfd);
    check("scratch write end O_NONBLOCK verified",
        after >= 0 && (after & nonblock) != 0, "flags=" + after);

    check("install URG HAN rc 0", install(SIGURG, HAN, wfd) == 0, "errno=" + lastErrno);
    Disp urgHan = describe(SIGURG);
    check("URG TRAMP", urgHan.kind == PosixSignalOps.KIND_TRAMP, urgHan.toString());
    check("URG HAN flags SA_SIGINFO", urgHan.flags == SA_SIGINFO, urgHan.toString());
    check("URG HAN mask empty", urgHan.maskEmpty == 1, urgHan.toString());

    check("install URG RST rc 0", install(SIGURG, RST, wfd) == 0, "errno=" + lastErrno);
    Disp urgRst = describe(SIGURG);
    check("URG RST flags as observed (Darwin set-but-unreported)",
        urgRst.flags == SA_RST_OBSERVED, urgRst.toString());

    check("install URG IGN rc 0", install(SIGURG, IGN, -1) == 0, "errno=" + lastErrno);
    check("URG IGN", describe(SIGURG).kind == PosixSignalOps.KIND_IGN, "not IGN");
    check("install URG DFL rc 0", install(SIGURG, DFL, -1) == 0, "errno=" + lastErrno);
    Disp urgDfl = describe(SIGURG);
    check("URG DFL", urgDfl.kind == PosixSignalOps.KIND_DFL, urgDfl.toString());
    check("URG DFL flags 0", urgDfl.flags == 0, urgDfl.toString());

    check("install WINCH RST rc 0", install(SIGWINCH, RST, wfd) == 0, "errno=" + lastErrno);
    Disp winchRst = describe(SIGWINCH);
    check("WINCH TRAMP", winchRst.kind == PosixSignalOps.KIND_TRAMP, winchRst.toString());
    check("WINCH RST flags as observed (Darwin set-but-unreported)",
        winchRst.flags == SA_RST_OBSERVED, winchRst.toString());
    check("install WINCH DFL rc 0", install(SIGWINCH, DFL, -1) == 0, "errno=" + lastErrno);
  }

  /**
   * Deterministic injected-failure probe for exactly the
   * installed-but-restore-failed branch: arm the one-shot, install HAN on
   * the URG scratch signal, and prove the outcome (distinct return code,
   * pinned errno, disposition installed, mask unchanged, one-shot
   * consumed). NO host signal delivery of any kind.
   */
  private static void phaseInjectedRestoreFail() {
    int wfd = scratchPipe[1];
    byte[] maskBefore = maskSnapshot();
    armInjectRestoreFail();
    int rc = install(SIGURG, HAN, wfd);
    check("injected install rc is INSTALLED_RESTORE_FAILED",
        rc == PosixSignalOps.INSTALLED_RESTORE_FAILED, "rc=" + rc);
    check("injected install errno EINVAL", lastErrno == EINVAL, "errno=" + lastErrno);
    Disp urg = describe(SIGURG);
    check("injected install IS installed (TRAMP)",
        urg.kind == PosixSignalOps.KIND_TRAMP, urg.toString());
    check("injected install flags SA_SIGINFO", urg.flags == SA_SIGINFO, urg.toString());
    check("injected install mask empty", urg.maskEmpty == 1, urg.toString());
    check("injected install mask unchanged (real restore ran)",
        Arrays.equals(maskSnapshot(), maskBefore), "mask touched");
    check("one-shot consumed: reinstall HAN rc 0",
        install(SIGURG, HAN, wfd) == 0, "errno=" + lastErrno);
    check("URG TRAMP after consumed reinstall",
        describe(SIGURG).kind == PosixSignalOps.KIND_TRAMP, "not TRAMP");
    check("injected probe cleanup DFL rc 0",
        install(SIGURG, DFL, -1) == 0, "errno=" + lastErrno);
    check("URG DFL after probe",
        describe(SIGURG).kind == PosixSignalOps.KIND_DFL, "dirty");
  }

  private static void phaseSnapshot() {
    byte[] first = maskSnapshot();
    byte[] second = maskSnapshot();
    check("snapshot length NSIG", first.length == NSIG, "len=" + first.length);
    check("snapshot deterministic", Arrays.equals(first, second), "nondeterministic");
    check("snapshot index 0 clear", first[0] == 0, "sig0 set?");
  }

  private static void phaseInvalid() {
    check("install sig 0 fails", install(0, DFL, -1) == -1, "rc 0?!");
    check("install sig 0 errno EINVAL", lastErrno == EINVAL, "errno=" + lastErrno);
    check("install sig 999 fails", install(999, DFL, -1) == -1, "rc 0?!");
    check("install sig 999 errno EINVAL", lastErrno == EINVAL, "errno=" + lastErrno);
    check("install bad spi fails", install(SIGURG, 42, -1) == -1, "rc 0?!");
    check("install bad spi errno EINVAL", lastErrno == EINVAL, "errno=" + lastErrno);
    check("install HAN fd -1 fails", install(SIGURG, HAN, -1) == -1, "rc 0?!");
    check("install HAN fd -1 errno EINVAL", lastErrno == EINVAL, "errno=" + lastErrno);
    check("install KILL fails", install(SIGKILL, IGN, -1) == -1, "rc 0?!");
    check("install KILL errno EINVAL", lastErrno == EINVAL, "errno=" + lastErrno);
    check("restore foreign kind fails",
        restore(SIGURG, PosixSignalOps.KIND_TRAMP, 0) == -1, "rc 0?!");
    check("restore foreign errno EINVAL", lastErrno == EINVAL, "errno=" + lastErrno);
    // NULL out-params refuse (C NULL checks).
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(errnoLayout);
      int rc;
      try {
        rc = (int) cDescribe.invokeExact(state, SIGURG, MemorySegment.NULL,
            arena.allocate(ValueLayout.JAVA_INT), arena.allocate(ValueLayout.JAVA_INT));
      } catch (Throwable t) {
        throw new IllegalStateException("direct describe-null failed: " + t, t);
      }
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      check("describe NULL kind fails", rc == -1, "rc 0?!");
      check("describe NULL errno EINVAL", lastErrno == EINVAL, "errno=" + lastErrno);
      try {
        rc = (int) cMaskSnapshot.invokeExact(state, MemorySegment.NULL, 128,
            arena.allocate(ValueLayout.JAVA_INT));
      } catch (Throwable t) {
        throw new IllegalStateException("direct snapshot-null failed: " + t, t);
      }
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      check("snapshot NULL out fails", rc == -1, "rc 0?!");
      MemorySegment out = arena.allocate(128);
      MemorySegment len = arena.allocate(ValueLayout.JAVA_INT);
      try {
        rc = (int) cMaskSnapshot.invokeExact(state, out, 2, len);
      } catch (Throwable t) {
        throw new IllegalStateException("direct snapshot-short failed: " + t, t);
      }
      lastErrno = state.get(ValueLayout.JAVA_INT, 0);
      check("snapshot short cap fails", rc == -1, "rc 0?!");
      check("snapshot short errno ERANGE", lastErrno == ERANGE, "errno=" + lastErrno);
    }
    check("URG still DFL after invalid battery",
        describe(SIGURG).kind == PosixSignalOps.KIND_DFL, "host touched");
  }

  private static void phaseRestore() {
    check("restore URG exact rc 0",
        restore(SIGURG, savedUrg.kind, savedUrg.flags) == 0, "errno=" + lastErrno);
    check("URG restored exact",
        describe(SIGURG).sameAs(savedUrg), describe(SIGURG).toString());
    check("restore WINCH exact rc 0",
        restore(SIGWINCH, savedWinch.kind, savedWinch.flags) == 0, "errno=" + lastErrno);
    check("WINCH restored exact",
        describe(SIGWINCH).sameAs(savedWinch), describe(SIGWINCH).toString());
  }

  private static void bestEffortRestore() {
    if (cDescribe == null) {
      return;
    }
    if (savedUrg != null) {
      try {
        restore(SIGURG, savedUrg.kind, savedUrg.flags);
        check("final URG exact", describe(SIGURG).sameAs(savedUrg), "dirty");
      } catch (Throwable t) {
        check("final URG exact", false, String.valueOf(t));
      }
    }
    if (savedWinch != null) {
      try {
        restore(SIGWINCH, savedWinch.kind, savedWinch.flags);
        check("final WINCH exact", describe(SIGWINCH).sameAs(savedWinch), "dirty");
      } catch (Throwable t) {
        check("final WINCH exact", false, String.valueOf(t));
      }
    }
    if (scratchPipe != null) {
      try {
        // PROCESS LIFETIME: after HAN/RST publication the scratch fds stay
        // alive until this owned JVM exits — never closed here, even though
        // this process never delivers. Retention is proven (both fds still
        // answer fcntl), not assumed.
        int g0 = fcntlGet(scratchPipe[0]);
        int g1 = fcntlGet(scratchPipe[1]);
        check("scratch fds retained (alive at end)",
            g0 >= 0 && g1 >= 0, "flags=" + g0 + "," + g1 + " errno=" + lastErrno);
        check("scratch write end still O_NONBLOCK at end",
            g1 >= 0 && (g1 & oNonblock()) != 0, "flags=" + g1);
      } catch (Throwable t) {
        check("scratch fds retained (alive at end)", false, String.valueOf(t));
      }
      scratchPipe = null;
    }
    try {
      check("counters zero at end (never delivered)",
          counter(cLostEagain) == 0 && counter(cLostError) == 0, "async drop?");
    } catch (Throwable t) {
      check("counters zero at end (never delivered)", false, String.valueOf(t));
    }
  }
}
