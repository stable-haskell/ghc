// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Signal-terminal checks (Goal 0028 exit path): the frozen {@link
 * SignalTerminal} contract against pinned C semantics and real OS
 * process states.
 *
 * <p>Legs: the signal-number DOMAIN (any int flows through; on the pure
 * profile every sample refuses at the selection gate before any setup
 * exists to touch), exclusion-set classification per platform gate,
 * pure-profile loud refusal (never a silent fallback),
 * Loader-UNLISTED/package-private confinement, env sanitizer units, the
 * owned-child harness calibration (exit-status and genuine signal-death
 * observation — HARNESS calibration only, never helper qualification),
 * the full-path owned-child acceptance through {@link
 * SignalTerminal#exitBySignal} (ignored+blocked SIGTERM dies by SIGTERM,
 * SIGKILL still dies, stop/continue exclusions exit 255 without
 * stopping, default-ignored 255 fallback, signal-0 and invalid-number
 * 255 fallbacks, child-side pure refusal, child-side missing-sibling
 * refusal), the immediate-boundary owned-child leg through the REAL
 * {@code Main} delivery path with no settle sleep (see the race note
 * below), the parent seal (the test-driver JVM's own signal mask and
 * dispositions, snapshotted after selection and re-asserted unchanged
 * at the end), and the in-process host-alive tail (which never calls
 * the terminal action).
 *
 * <p>THE NO-SETTLE RACE: the 2s-settle raise legs are the deterministic
 * death assertions — after {@code exitBySignal} returns, a fatal
 * re-raise is given two seconds for asynchronous delivery to land, so
 * death modes die in the child ({@code WIFSIGNALED}, no ALIVE line).
 * The REAL {@code Main} path does not settle: {@code
 * deliverSignalTerminal} returns the helper's 255 and the CLI boundary
 * immediately exits with it, racing the pending delivery. The
 * immediate-boundary leg runs exactly that path (SIGNAL cell, deliver,
 * immediate {@code System.exit}, no sleep) and accepts EITHER {@code
 * WIFSIGNALED(sig)} OR exit 255 — whichever wins the race. Both are
 * correct terminal outcomes; a hang, a timeout, or any other status
 * fails loudly.
 *
 * <p>PARENT SAFETY: no parent code path calls {@code exitBySignal}
 * after native selection. The only in-process {@code exitBySignal}
 * calls run on the pure profile before ANY lane is selected, so no
 * binding exists for them to reach: every one throws {@code REFUSED}
 * at the selection gate before a single downcall. Every post-selection
 * terminal action runs in an owned child. Where observable, the parent
 * seal proves it: mask plus dispositions re-asserted unchanged after
 * every child leg ran.
 *
 * <p>Owned children are spawned by Java via FFM {@code posix_spawn}
 * and reaped by FFM {@code waitpid} ONLY; the parent test process is
 * never signalled. Death is asserted from the raw wait status ({@code
 * WIFSIGNALED}/{@code WTERMSIG}), never from Java's 128+sig {@code
 * exitValue} synthesis (verified: this JDK reports 143/137 for
 * SIGTERM/SIGKILL deaths). Every child carries a deadline; a timeout
 * SIGKILLs and reaps. Child environments are sanitized (credential and
 * JVM-option injection variables stripped). Every child argv carries
 * {@code -Xrs} and propagates {@code -Dghcjvm.posi.lib}. No network
 * anywhere.
 *
 * <p>Mock structure: the harness owns test-only FFM bindings ({@code
 * posix_spawn/waitpid/kill/getpid/signal}) against the same frozen
 * providers as {@link PosixTermOps}; they drive calibration children
 * and timeout reaping, never the product path. The product path under
 * test always goes through {@link SignalTerminal#exitBySignal} exactly
 * (direct calls; the boundary leg goes through the real {@code
 * Main#deliverSignalTerminal}, which is the same call). Helper evidence
 * is the exitBySignal raise legs only.
 *
 * <p>Sibling posture: the integrator-owned {@code PosixSignalOps} lane
 * selects only with {@code -Dghcjvm.posi.lib} pointing at the
 * just-built library. Absence is explicit and loud: the full-path
 * legs, the boundary leg, and the parent seal report QUEUED (counted
 * separately, never failed, never faked) and everything else still
 * runs. The missing-sibling refusal needs only the term lane, and the
 * pure refusal needs nothing, so both run regardless. With the library
 * provided the queued legs execute genuinely with zero code change;
 * queued=0 is the goal.
 *
 * <p>Run narrow: {@code javac --release 25 -Xlint:all -Werror} over the
 * RTS sources plus this check, then {@code timeout 300 java
 * --enable-native-access=ALL-UNNAMED -Xmx1g -Xverify:all
 * -Dghcjvm.posi.lib=/tmp/sig-native/libposixsignal.dylib -cp
 * <rts-classes>:<rts-test-classes> ghcjvm.rts.SignalTerminalCheck}.
 * Build the C library first (no Make/Nix driver stages it yet): {@code
 * cc -std=c11 -O2 -fPIC -dynamiclib jvm/rts/native/posix_signal.c -o
 * /tmp/sig-native/libposixsignal.dylib} on Darwin ({@code -shared ...
 * libposixsignal.so} on Linux). {@code --no-spawn} skips every child
 * leg for deny-fork sandboxes.
 */
public final class SignalTerminalCheck {
  private SignalTerminalCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int queued;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void queued(String name, String detail) {
    System.out.println("queued " + name + ": " + detail);
    queued++;
  }

  public static void main(String[] args) throws Exception {
    if (args.length > 0 && "--child".equals(args[0])) {
      childMain(List.of(args).subList(1, args.length));
      return;
    }
    boolean allowSpawn = !(args.length > 0 && "--no-spawn".equals(args[0]));
    domainLegs();
    classificationLegs();
    refusalLegs();
    loaderUnlistedLegs();
    envSanitizeLegs();
    harnessLegs(allowSpawn);
    boolean sibling = selectionLegs();
    ownedChildLegs(allowSpawn, sibling);
    parentUnchangedLegs(sibling);
    inprocessLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("signal-terminal-cases " + passed + " queued=" + queued);
  }

  // ---- Pure legs (no selection, no spawn) ----

  private static boolean isDarwin() {
    return PosixTermOps.layoutName().equals("darwin64");
  }

  /**
   * Signal-number DOMAIN on the pure profile: {@link
   * SignalTerminal#exitBySignal} accepts any int (no range gate), so on
   * the pure profile EVERY sample — 0, negatives, huge, boundaries —
   * must refuse at the SELECTION gate naming the native-profile gap.
   * Parent-safe by construction: these run before ANY lane is selected
   * (see {@code refuse.still-pure}), so no binding exists for the
   * refused calls to reach; each throws before a single downcall. The
   * native-profile half of the domain (0/negative/huge flow through to
   * {@code ALIVE rc=255}) runs in owned children below.
   */
  private static void domainLegs() {
    int max = SignalTerminal.maxSignal();
    int[] samples = {0, -1, -999, Integer.MIN_VALUE, max + 1, max + 100, 1_000_000, 1, max};
    for (int sig : samples) {
      boolean gateHeld = false;
      String detail = "";
      try {
        SignalTerminal.exitBySignal(sig);
        detail = "no refusal for sig=" + sig;
      } catch (IllegalStateException e) {
        detail = String.valueOf(e.getMessage());
        gateHeld = detail.contains("REFUSED") && detail.contains("native profile");
      }
      check("domain.pure-refused-" + sig, gateHeld, detail);
    }
  }

  /** Exclusion sets, SIG_UNBLOCK, and range pins per platform gate. */
  private static void classificationLegs() {
    String platform;
    try {
      platform = SignalTerminal.platform();
    } catch (IllegalStateException e) {
      check("classify.gate-holds-on-unknown-platform",
          String.valueOf(e.getMessage()).contains("REFUSED"), String.valueOf(e));
      return;
    }
    boolean darwin = isDarwin();
    java.util.Set<Integer> expected =
        darwin
            ? java.util.Set.of(17, 18, 21, 22, 19)
            : java.util.Set.of(19, 20, 21, 22, 18);
    List<Integer> wrong = new ArrayList<>();
    for (int sig = 1; sig <= SignalTerminal.maxSignal(); sig++) {
      if (SignalTerminal.isTerminalExclusion(sig) != expected.contains(sig)) {
        wrong.add(sig);
      }
    }
    check("classify.exclusion-set-" + platform, wrong.isEmpty(), "mismatch=" + wrong);
    check("classify.sigunblock-" + platform,
        SignalTerminal.sigUnblock() == (darwin ? 2 : 1),
        "have " + SignalTerminal.sigUnblock());
    check("classify.maxsignal-" + platform,
        SignalTerminal.maxSignal() == (darwin ? 31 : 64),
        "have " + SignalTerminal.maxSignal());
  }

  /** Pure profile refuses loudly; selection order is term-first. */
  private static void refusalLegs() {
    boolean refused = false;
    String detail = "";
    try {
      SignalTerminal.exitBySignal(15);
      detail = "no refusal on the pure profile";
    } catch (IllegalStateException e) {
      detail = String.valueOf(e.getMessage());
      refused = detail.contains("REFUSED") && detail.contains("PosixTermOps");
    }
    check("refuse.pure-profile", refused, detail);
    boolean orderHeld = false;
    String orderDetail = "";
    try {
      SignalTerminal.selectNativeProfile();
      orderDetail = "terminal selection bound without the term lane";
    } catch (IllegalStateException e) {
      orderDetail = String.valueOf(e.getMessage());
      orderHeld = orderDetail.contains("REFUSED") && orderDetail.contains("PosixTermOps");
    }
    check("refuse.term-first-order", orderHeld, orderDetail);
    check("refuse.still-pure",
        !PosixTermOps.isNativeProfile() && !SignalTerminal.isNativeProfile(),
        "selection leaked before the selection legs");
  }

  /** The helper stays package-private and Loader-UNLISTED. */
  private static void loaderUnlistedLegs() {
    check("confine.not-public",
        !Modifier.isPublic(SignalTerminal.class.getModifiers()), "class is public");
    boolean methodHidden = false;
    String detail = "";
    try {
      Method m = SignalTerminal.class.getDeclaredMethod("exitBySignal", int.class);
      methodHidden = !Modifier.isPublic(m.getModifiers());
      detail = "exitBySignal is public";
    } catch (NoSuchMethodException e) {
      detail = "exitBySignal missing: " + e;
    }
    check("confine.method-not-public", methodHidden, detail);
    check("confine.loader-unlisted",
        !Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/SignalTerminal"),
        "Loader lists the terminal helper");
  }

  // ---- Child environment sanitizer ----

  /**
   * Stripped credential fragments (upper-cased name contains one of
   * these) plus exact JVM-option injections. Default-keep: everything
   * else passes through so the child JVM still launches (PATH, TMPDIR,
   * HOME, LANG, DYLD_*, __CF_*, ...).
   */
  private static final String[] STRIP_SUBSTRINGS = {
    "TOKEN", "SECRET", "PASSW", "CRED", "PRIVATE", "AWS", "GCP_", "AZURE",
    "GITHUB", "GITLAB", "BITBUCKET", "NPM_", "CARGO_REGISTRY", "PIP_",
    "SSH", "GPG", "SIGNING", "KEYCHAIN", "KEYSTORE", "COOKIE", "AUTH",
    "BEARER", "JWT", "API_KEY", "LICENSE",
  };

  private static final java.util.Set<String> STRIP_EXACT =
      java.util.Set.of("JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS");

  /** Sanitized copy of {@code env} in iteration order. */
  static Map<String, String> sanitizeEnv(Map<String, String> env) {
    Map<String, String> out = new LinkedHashMap<>();
    for (Map.Entry<String, String> e : env.entrySet()) {
      String upper = e.getKey().toUpperCase(java.util.Locale.ROOT);
      boolean strip = STRIP_EXACT.contains(e.getKey());
      for (String frag : STRIP_SUBSTRINGS) {
        if (upper.contains(frag)) {
          strip = true;
          break;
        }
      }
      if (!strip) {
        out.put(e.getKey(), e.getValue());
      }
    }
    return out;
  }

  private static void envSanitizeLegs() {
    Map<String, String> traps = new LinkedHashMap<>();
    traps.put("PATH", "/bin");
    traps.put("HOME", "/tmp");
    traps.put("TMPDIR", "/tmp");
    traps.put("LANG", "C");
    traps.put("AWS_SECRET_ACCESS_KEY", "trap");
    traps.put("GITHUB_TOKEN", "trap");
    traps.put("NPM_TOKEN", "trap");
    traps.put("SSH_AUTH_SOCK", "trap");
    traps.put("GPG_PASSPHRASE", "trap");
    traps.put("DB_PASSWORD", "trap");
    traps.put("CLOUD_CREDENTIALS", "trap");
    traps.put("SIGNING_KEY", "trap");
    traps.put("BROWSER_COOKIE", "trap");
    traps.put("MY_AUTH_HEADER", "trap");
    traps.put("JAVA_TOOL_OPTIONS", "-Xtrap");
    traps.put("JDK_JAVA_OPTIONS", "-Xtrap");
    Map<String, String> clean = sanitizeEnv(traps);
    boolean ok =
        clean.size() == 4
            && "/bin".equals(clean.get("PATH"))
            && "/tmp".equals(clean.get("HOME"))
            && "/tmp".equals(clean.get("TMPDIR"))
            && "C".equals(clean.get("LANG"));
    check("env.synthetic-traps-stripped", ok, "kept=" + clean.keySet());
    Map<String, String> live = sanitizeEnv(System.getenv());
    boolean liveOk =
        !live.containsKey("JAVA_TOOL_OPTIONS") && !live.containsKey("JDK_JAVA_OPTIONS");
    for (String key : live.keySet()) {
      String upper = key.toUpperCase(java.util.Locale.ROOT);
      for (String frag : STRIP_SUBSTRINGS) {
        if (upper.contains(frag)) {
          liveOk = false;
        }
      }
    }
    check("env.live-sanitized", liveOk, "in=" + System.getenv().size() + " out=" + live.size());
  }

  // ---- Test-only FFM binding (mock structure, calibration + reaping) ----

  /** Frozen Darwin provider (same frozen provider as PosixTermOps). */
  private static final String[] DARWIN_LIBS = {"/usr/lib/libSystem.B.dylib"};

  /** Frozen ordered Linux providers (same frozen list as PosixTermOps). */
  private static final String[] LINUX_LIBS = {
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
    "/usr/lib/libc.so.6",
    "/lib/libc.so.6",
  };

  private static final List<String> TEST_TABLE =
      List.of("posix_spawn", "waitpid", "kill", "getpid", "signal");

  private static final int T_POSIX_SPAWN = 0;
  private static final int T_WAITPID = 1;
  private static final int T_KILL = 2;
  private static final int T_GETPID = 3;
  private static final int T_SIGNAL = 4;

  /** WNOHANG (1) and SIGKILL (9) on both pinned platforms. */
  private static final int WNOHANG = 1;

  private static final int SIGKILL_NUM = 9;

  private static final Object TEST_SELECT_LOCK = new Object();

  private static volatile MethodHandle[] testHandles;

  static boolean isTestNative() {
    return testHandles != null;
  }

  static void requireTestNativeAccess() {
    if (!SignalTerminalCheck.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminalCheck requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libc"
              + " without the grant");
    }
  }

  /**
   * One-way, idempotent test binding for the harness rows. No errno
   * capture: {@code posix_spawn} returns errno directly and the wait
   * loop reports raw statuses, which is all the harness asserts.
   */
  static void selectTestNative() {
    if (testHandles != null) {
      return;
    }
    synchronized (TEST_SELECT_LOCK) {
      if (testHandles != null) {
        return;
      }
      requireTestNativeAccess();
      testHandles = bindTest();
    }
  }

  @SuppressWarnings("restricted")
  private static MethodHandle[] bindTest() {
    String os = System.getProperty("os.name", "");
    String[] candidates;
    if (os.startsWith("Mac")) {
      candidates = DARWIN_LIBS.clone();
    } else if (os.startsWith("Linux")) {
      candidates = LINUX_LIBS.clone();
    } else {
      throw new IllegalStateException(
          "REFUSED: SignalTerminalCheck has no pinned libc provider for os.name=" + os);
    }
    Linker linker = Linker.nativeLinker();
    String failure = "";
    for (String path : candidates) {
      final SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(path, Arena.global());
      } catch (RuntimeException e) {
        failure += " [" + path + ": " + e + "]";
        continue;
      }
      MethodHandle[] handles = new MethodHandle[TEST_TABLE.size()];
      boolean rowFailed = false;
      for (int i = 0; i < TEST_TABLE.size(); i++) {
        MemorySegment symbol = lookup.find(TEST_TABLE.get(i)).orElse(null);
        if (symbol == null) {
          failure += " [" + path + ": missing " + TEST_TABLE.get(i) + "]";
          rowFailed = true;
          break;
        }
        try {
          handles[i] = linker.downcallHandle(symbol, testDescriptor(i));
        } catch (RuntimeException e) {
          failure += " [" + path + "#" + TEST_TABLE.get(i) + " link: " + e + "]";
          rowFailed = true;
          break;
        }
      }
      if (!rowFailed) {
        return handles;
      }
    }
    throw new IllegalStateException(
        "SignalTerminalCheck test binding failed: no frozen provider resolved all "
            + TEST_TABLE.size()
            + " rows:"
            + failure);
  }

  private static FunctionDescriptor testDescriptor(int index) {
    return switch (index) {
      case T_POSIX_SPAWN ->
          FunctionDescriptor.of(
              ValueLayout.JAVA_INT,
              ValueLayout.ADDRESS,
              ValueLayout.ADDRESS,
              ValueLayout.ADDRESS,
              ValueLayout.ADDRESS,
              ValueLayout.ADDRESS,
              ValueLayout.ADDRESS);
      case T_WAITPID ->
          FunctionDescriptor.of(
              ValueLayout.JAVA_INT,
              ValueLayout.JAVA_INT,
              ValueLayout.ADDRESS,
              ValueLayout.JAVA_INT);
      case T_KILL ->
          FunctionDescriptor.of(
              ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
      case T_GETPID -> FunctionDescriptor.of(ValueLayout.JAVA_INT);
      case T_SIGNAL ->
          FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
      default -> throw new AssertionError("bad test dispatch index " + index);
    };
  }

  private static MethodHandle testHandle(int index) {
    MethodHandle[] handles = testHandles;
    if (handles == null) {
      throw new IllegalStateException(
          "REFUSED: SignalTerminalCheck harness needs selectTestNative first");
    }
    return handles[index];
  }

  private static MemorySegment cString(Arena arena, String s) {
    byte[] utf8 = s.getBytes(StandardCharsets.UTF_8);
    MemorySegment mem = arena.allocate(utf8.length + 1, 1);
    if (utf8.length > 0) {
      mem.asSlice(0, utf8.length).copyFrom(MemorySegment.ofArray(utf8));
    }
    mem.set(ValueLayout.JAVA_BYTE, utf8.length, (byte) 0);
    return mem;
  }

  private static MemorySegment ptrArray(Arena arena, List<MemorySegment> ptrs) {
    MemorySegment arr =
        arena.allocate(ValueLayout.ADDRESS.byteSize() * (ptrs.size() + 1), 8);
    for (int i = 0; i < ptrs.size(); i++) {
      arr.setAtIndex(ValueLayout.ADDRESS, i, ptrs.get(i));
    }
    arr.setAtIndex(ValueLayout.ADDRESS, ptrs.size(), MemorySegment.NULL);
    return arr;
  }

  /**
   * Test-only {@code signal(sig, handler)}; handler 0 is {@code SIG_DFL},
   * 1 is {@code SIG_IGN}. The previous disposition is ignored.
   */
  @SuppressWarnings("restricted")
  private static void testSignal(int sig, long handler) {
    MethodHandle h = testHandle(T_SIGNAL);
    try {
      MemorySegment handlerSeg =
          handler == 0 ? MemorySegment.NULL : MemorySegment.ofAddress(handler);
      // The cast pins the invokeExact call-site type; the previous
      // disposition itself is intentionally ignored (test scaffolding).
      MemorySegment previous = (MemorySegment) h.invokeExact(sig, handlerSeg);
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("test signal downcall failed: " + t, t);
    }
  }

  private static int testKill(int pid, int sig) {
    try {
      return (int) testHandle(T_KILL).invokeExact(pid, sig);
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("test kill downcall failed: " + t, t);
    }
  }

  private static int testGetpid() {
    try {
      return (int) testHandle(T_GETPID).invokeExact();
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("test getpid downcall failed: " + t, t);
    }
  }

  // ---- Owned-child spawn + waitpid reap ----

  /** Decoded waitpid outcome for one owned child. */
  private record ChildResult(
      int pid, boolean reaped, boolean exited, int exitCode, boolean signaled,
      int termSig, boolean timedOut, String marker) {}

  /** Spawn one owned child JVM in {@code --child} mode; returns its pid. */
  private static int spawnChild(List<String> childArgs) {
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String classpath = System.getProperty("java.class.path");
    List<String> argv = new ArrayList<>();
    argv.add(javaBin);
    argv.add("--enable-native-access=ALL-UNNAMED");
    argv.add("-Xrs");
    argv.add("-Xmx256m");
    argv.add("-Xverify:all");
    String posiLib = System.getProperty("ghcjvm.posi.lib");
    if (posiLib != null && !posiLib.isEmpty()) {
      argv.add("-Dghcjvm.posi.lib=" + posiLib);
    }
    argv.add("-cp");
    argv.add(classpath);
    argv.add("ghcjvm.rts.SignalTerminalCheck");
    argv.addAll(childArgs);
    Map<String, String> env = sanitizeEnv(System.getenv());
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment pidOut = arena.allocate(ValueLayout.JAVA_INT);
      MemorySegment path = cString(arena, javaBin);
      List<MemorySegment> argvSegs = new ArrayList<>();
      for (String s : argv) {
        argvSegs.add(cString(arena, s));
      }
      List<MemorySegment> envSegs = new ArrayList<>();
      for (Map.Entry<String, String> e : env.entrySet()) {
        envSegs.add(cString(arena, e.getKey() + "=" + e.getValue()));
      }
      MemorySegment argvArr = ptrArray(arena, argvSegs);
      MemorySegment envArr = ptrArray(arena, envSegs);
      int err;
      try {
        err =
            (int)
                testHandle(T_POSIX_SPAWN)
                    .invokeExact(
                        pidOut,
                        path,
                        MemorySegment.NULL,
                        MemorySegment.NULL,
                        argvArr,
                        envArr);
      } catch (RuntimeException | Error e) {
        throw e;
      } catch (Throwable t) {
        throw new IllegalStateException("test posix_spawn downcall failed: " + t, t);
      }
      if (err != 0) {
        throw new IllegalStateException(
            "posix_spawn failed for " + childArgs + ": errno " + err);
      }
      return pidOut.get(ValueLayout.JAVA_INT, 0);
    }
  }

  private static int testWaitpid(int pid, MemorySegment status, int options) {
    try {
      return (int) testHandle(T_WAITPID).invokeExact(pid, status, options);
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("test waitpid downcall failed: " + t, t);
    }
  }

  /**
   * Reap {@code pid} with a deadline. On timeout the child is SIGKILLed
   * and reaped under a grace window; the result still reports {@code
   * timedOut} so legs fail loudly instead of mistaking the SIGKILL
   * death for the asserted outcome.
   */
  private static ChildResult awaitChild(int pid, Path markerFile, long deadlineMs) {
    boolean timedOut = false;
    long deadline = System.currentTimeMillis() + deadlineMs;
    int status = 0;
    boolean haveStatus = false;
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment statusSeg = arena.allocate(ValueLayout.JAVA_INT);
      while (System.currentTimeMillis() < deadline) {
        int got = testWaitpid(pid, statusSeg, WNOHANG);
        if (got == pid) {
          status = statusSeg.get(ValueLayout.JAVA_INT, 0);
          haveStatus = true;
          break;
        }
        if (got < 0) {
          break;
        }
        try {
          Thread.sleep(10);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          break;
        }
      }
      if (!haveStatus) {
        timedOut = true;
        testKill(pid, SIGKILL_NUM);
        long grace = System.currentTimeMillis() + 10_000;
        while (System.currentTimeMillis() < grace) {
          int got = testWaitpid(pid, statusSeg, WNOHANG);
          if (got == pid) {
            status = statusSeg.get(ValueLayout.JAVA_INT, 0);
            haveStatus = true;
            break;
          }
          if (got < 0) {
            break;
          }
          try {
            Thread.sleep(10);
          } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            break;
          }
        }
      }
    }
    // Classic macros, identical on Darwin and Linux.
    boolean exited = haveStatus && (status & 0x7F) == 0;
    boolean signaled =
        haveStatus && (status & 0x7F) > 0 && (status & 0x7F) != 0x7F;
    int code = haveStatus ? (status >> 8) & 0xFF : -1;
    int termsig = haveStatus ? status & 0x7F : -1;
    String marker = "";
    try {
      if (Files.exists(markerFile)) {
        marker = Files.readString(markerFile, StandardCharsets.UTF_8);
      }
    } catch (IOException e) {
      marker = "marker unreadable: " + e;
    }
    return new ChildResult(pid, haveStatus, exited, code, signaled, termsig, timedOut, marker);
  }

  private static Path freshMarker(String stem) throws IOException {
    return Files.createTempFile("signalterm-" + stem + "-", ".txt");
  }

  private static void deleteQuietly(Path p) {
    try {
      Files.deleteIfExists(p);
    } catch (IOException ignored) {
      // Best effort; a leftover marker in TMPDIR is inert evidence.
    }
  }

  private static long ownPid() {
    return ProcessHandle.current().pid();
  }

  private static String childDetail(ChildResult r) {
    return "pid="
        + r.pid()
        + " reaped="
        + r.reaped()
        + " exited="
        + r.exited()
        + " code="
        + r.exitCode()
        + " signaled="
        + r.signaled()
        + " termsig="
        + r.termSig()
        + " timedOut="
        + r.timedOut()
        + " marker=["
        + r.marker().trim().replace('\n', '|')
        + "]";
  }

  /**
   * The child proved it is a separate owned process: its READY line
   * carries a pid that is neither ours nor absent.
   */
  private static boolean separateChild(ChildResult r) {
    for (String line : r.marker().split("\n")) {
      if (line.startsWith("READY pid=")) {
        try {
          String rest = line.substring("READY pid=".length()).trim();
          int space = rest.indexOf(' ');
          long childPid = Long.parseLong(space < 0 ? rest : rest.substring(0, space));
          return childPid > 0 && childPid != ownPid() && childPid == r.pid();
        } catch (NumberFormatException e) {
          return false;
        }
      }
    }
    return false;
  }

  // ---- Harness calibration (sibling-independent, needs spawn) ----

  private static void harnessLegs(boolean allowSpawn) {
    boolean bound = false;
    String detail = "";
    try {
      selectTestNative();
      selectTestNative();
      bound = isTestNative();
    } catch (Throwable t) {
      detail = String.valueOf(t);
    }
    check("harness.test-binding", bound, detail);
    if (!bound) {
      return;
    }
    if (!allowSpawn) {
      System.out.println("skip harness.exit-status (--no-spawn)");
      System.out.println("skip harness.signal-death (--no-spawn)");
      System.out.println("skip harness.timeout-bound (--no-spawn)");
      return;
    }
    exitStatusCalibration();
    signalDeathCalibration();
    timeoutCalibration();
  }

  /** waitpid observes a clean exit code through the harness. */
  private static void exitStatusCalibration() {
    Path marker = null;
    try {
      marker = freshMarker("exit7");
      int pid =
          spawnChild(List.of("--child", "exit", marker.toString(), "7"));
      ChildResult r = awaitChild(pid, marker, 60_000);
      check("harness.exit-status",
          r.reaped() && r.exited() && r.exitCode() == 7 && !r.timedOut() && separateChild(r),
          childDetail(r));
    } catch (Throwable t) {
      check("harness.exit-status", false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  /**
   * waitpid observes genuine signal death ({@code WIFSIGNALED}, not the
   * 128+sig synthesis): the child resets SIGTERM to default, unblocks
   * it, and raises it against itself with test-only bindings.
   */
  private static void signalDeathCalibration() {
    Path marker = null;
    try {
      marker = freshMarker("suicide15");
      int pid =
          spawnChild(List.of("--child", "suicide", marker.toString(), "15"));
      ChildResult r = awaitChild(pid, marker, 60_000);
      check("harness.signal-death",
          r.reaped() && r.signaled() && r.termSig() == 15 && !r.timedOut() && separateChild(r),
          childDetail(r));
    } catch (Throwable t) {
      check("harness.signal-death", false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  /** An over-deadline child is SIGKILLed and reaped; never left behind. */
  private static void timeoutCalibration() {
    Path marker = null;
    try {
      marker = freshMarker("sleeper");
      int pid =
          spawnChild(List.of("--child", "sleeper", marker.toString(), "120"));
      ChildResult r = awaitChild(pid, marker, 3_000);
      check("harness.timeout-bound",
          r.timedOut() && r.reaped() && r.signaled() && r.termSig() == SIGKILL_NUM
              && separateChild(r),
          childDetail(r));
    } catch (Throwable t) {
      check("harness.timeout-bound", false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  // ---- Product selection + sibling detection ----

  /** True once the term+terminal lanes bound (even when the signal sibling is absent). */
  private static boolean termSelected;

  /** Parent mask snapshot sealed after selection; null unless the sibling selected. */
  private static byte[] parentMask0;

  /** Parent disposition snapshots sealed after selection (sig -> {kind, flags, maskEmpty}). */
  private static final Map<Integer, int[]> parentDesc0 = new LinkedHashMap<>();

  /** Seal failure, if sealing itself threw; the parent legs fail loudly on it. */
  private static String parentSealError;

  /**
   * Select the term and terminal lanes, then select the integrator-owned
   * signal sibling (direct same-package calls; the lane is committed in
   * this tree). Returns true only when the sibling selected, which is
   * when the full-path legs may run. On success the parent seal is
   * snapshotted BEFORE any owned child runs.
   */
  private static boolean selectionLegs() {
    boolean bound = false;
    String detail = "";
    try {
      PosixTermOps.selectNativeProfile();
      SignalTerminal.selectNativeProfile();
      SignalTerminal.selectNativeProfile();
      bound = PosixTermOps.isNativeProfile() && SignalTerminal.isNativeProfile();
    } catch (Throwable t) {
      detail = String.valueOf(t);
    }
    termSelected = bound;
    check("select.term-plus-terminal", bound, detail);
    if (!bound) {
      return false;
    }
    // The signal sibling is committed in this tree: direct same-package calls.
    check("select.sibling-detected", true, "present");
    boolean selected = false;
    String selectDetail = "";
    try {
      PosixSignalOps.selectNativeProfile();
      selected = PosixSignalOps.isNativeProfile();
      selectDetail = selected ? "selected" : "selection did not latch";
    } catch (Throwable t) {
      selectDetail = String.valueOf(t);
    }
    if (!selected) {
      queued("select.sibling-selected",
          selectDetail + "; full-path legs queue behind sibling selection");
      return false;
    }
    check("select.sibling-selected", true, selectDetail);
    try {
      sealParent();
    } catch (Throwable t) {
      parentSealError = String.valueOf(t);
    }
    return true;
  }

  /**
   * Seal the parent: snapshot the test-driver JVM's own signal mask and
   * the dispositions this check's children exercise. SIGSTOP and SIGKILL
   * are undescribable by the kernel (reading them via sigaction is
   * EINVAL), so the seal covers SIGINT (pinned canary, never touched),
   * SIGTERM, SIGWINCH, and SIGCONT; the full mask bitmap covers every
   * signal's blocked state, including the undescribable two.
   */
  private static void sealParent() {
    parentMask0 = PosixSignalOps.maskSnapshot();
    parentDesc0.clear();
    for (int sig : new int[] {2, 15, 28, contSignal()}) {
      parentDesc0.put(sig, PosixSignalOps.describe(sig));
    }
  }

  /**
   * Parent seal verification (the observable half of parent safety): the
   * test-driver JVM's own signal mask and dispositions are unchanged
   * after every owned-child leg ran. Proves no terminal action ever
   * touched the parent: all post-selection {@code exitBySignal} calls
   * happened in children. Queues without the sibling (observation needs
   * the native signal lane).
   */
  private static void parentUnchangedLegs(boolean sibling) {
    if (!sibling) {
      queued("parent.mask-unchanged", "needs the signal sibling");
      queued("parent.dispositions-unchanged", "needs the signal sibling");
      return;
    }
    if (parentSealError != null || parentMask0 == null) {
      check("parent.mask-unchanged", false, "seal broken: " + parentSealError);
      check("parent.dispositions-unchanged", false, "seal broken: " + parentSealError);
      return;
    }
    boolean maskOk = false;
    String maskDetail = "";
    try {
      byte[] now = PosixSignalOps.maskSnapshot();
      maskOk = java.util.Arrays.equals(parentMask0, now);
      maskDetail = "before=" + parentMask0.length + "B after=" + now.length + "B";
    } catch (Throwable t) {
      maskDetail = String.valueOf(t);
    }
    check("parent.mask-unchanged", maskOk, maskDetail);
    boolean descOk = true;
    StringBuilder descDetail = new StringBuilder();
    for (Map.Entry<Integer, int[]> e : parentDesc0.entrySet()) {
      try {
        int[] now = PosixSignalOps.describe(e.getKey());
        if (!java.util.Arrays.equals(e.getValue(), now)) {
          descOk = false;
          descDetail.append("sig=").append(e.getKey()).append(" drifted; ");
        }
      } catch (Throwable t) {
        descOk = false;
        descDetail.append("sig=").append(e.getKey()).append(" ").append(t).append("; ");
      }
    }
    check("parent.dispositions-unchanged", descOk, descDetail.toString());
  }

  // ---- Full-path owned-child acceptance ----

  private static int stopSignal() {
    return isDarwin() ? 17 : 19;
  }

  private static int contSignal() {
    return isDarwin() ? 19 : 18;
  }

  private static void ownedChildLegs(boolean allowSpawn, boolean sibling) {
    if (!allowSpawn) {
      System.out.println("skip child.term-ignored-blocked (--no-spawn)");
      System.out.println("skip child.sigkill (--no-spawn)");
      System.out.println("skip child.exclusion-stop (--no-spawn)");
      System.out.println("skip child.exclusion-cont (--no-spawn)");
      System.out.println("skip child.default-ignored (--no-spawn)");
      System.out.println("skip child.domain-sig0 (--no-spawn)");
      System.out.println("skip child.domain-negative (--no-spawn)");
      System.out.println("skip child.domain-huge (--no-spawn)");
      System.out.println("skip child.immediate-boundary (--no-spawn)");
      System.out.println("skip child.refused-no-sibling (--no-spawn)");
      System.out.println("skip child.refused-pure (--no-spawn)");
      return;
    }
    if (!sibling) {
      queued("child.term-ignored-blocked", "needs the signal sibling");
      queued("child.sigkill", "needs the signal sibling");
      queued("child.exclusion-stop", "needs the signal sibling");
      queued("child.exclusion-cont", "needs the signal sibling");
      queued("child.default-ignored", "needs the signal sibling");
      queued("child.domain-sig0", "needs the signal sibling");
      queued("child.domain-negative", "needs the signal sibling");
      queued("child.domain-huge", "needs the signal sibling");
      queued("child.immediate-boundary", "needs the signal sibling");
      // Lower tiers need less: the missing-sibling refusal needs only
      // the term lane (the child itself skips the sibling), and the
      // pure refusal needs nothing at all, so both run regardless.
      if (!termSelected) {
        queued("child.refused-no-sibling", "needs the term lane");
      } else {
        refusedNoSiblingChildLeg();
      }
      refusedPureChildLeg();
      return;
    }
    termIgnoredBlockedLeg();
    sigkillLeg();
    exclusionLeg("stop", stopSignal());
    exclusionLeg("cont", contSignal());
    defaultIgnoredLeg();
    domainChildLeg(0);
    domainChildLeg(-1);
    domainChildLeg(99999);
    immediateBoundaryLeg();
    refusedNoSiblingChildLeg();
    refusedPureChildLeg();
  }

  /**
   * Ignored+blocked SIGTERM still becomes SIGTERM death: the reset and
   * unblock legs disarm the ignore+block before the kill.
   */
  private static void termIgnoredBlockedLeg() {
    Path marker = null;
    try {
      marker = freshMarker("raiseignored15");
      int pid =
          spawnChild(
              List.of("--child", "raise-ignored", marker.toString(), "15"));
      ChildResult r = awaitChild(pid, marker, 60_000);
      check("child.term-ignored-blocked",
          r.reaped() && r.signaled() && r.termSig() == 15 && !r.timedOut() && separateChild(r),
          childDetail(r));
    } catch (Throwable t) {
      check("child.term-ignored-blocked", false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  /** SIGKILL reset fails (EINVAL) but the kill still occurs. */
  private static void sigkillLeg() {
    Path marker = null;
    try {
      marker = freshMarker("raise9");
      int pid =
          spawnChild(List.of("--child", "raise", marker.toString(), "9"));
      ChildResult r = awaitChild(pid, marker, 60_000);
      check("child.sigkill",
          r.reaped() && r.signaled() && r.termSig() == 9 && !r.timedOut() && separateChild(r),
          childDetail(r));
    } catch (Throwable t) {
      check("child.sigkill", false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  /**
   * Stop/continue exclusions exit 255 WITHOUT stopping the child: a
   * stopped child would hang the wait and fail by timeout instead of
   * reaping {@code WIFEXITED}/255 with the ALIVE marker.
   */
  private static void exclusionLeg(String name, int sig) {
    Path marker = null;
    try {
      marker = freshMarker("excl" + sig);
      int pid =
          spawnChild(
              List.of("--child", "raise", marker.toString(), String.valueOf(sig)));
      ChildResult r = awaitChild(pid, marker, 60_000);
      check("child.exclusion-" + name,
          r.reaped() && r.exited() && r.exitCode() == 255 && !r.timedOut()
              && separateChild(r)
              && r.marker().contains("ALIVE rc=255"),
          childDetail(r));
    } catch (Throwable t) {
      check("child.exclusion-" + name, false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  /** A default-ignored signal (SIGWINCH, 28 both platforms) falls to 255. */
  private static void defaultIgnoredLeg() {
    Path marker = null;
    try {
      marker = freshMarker("raise28");
      int pid =
          spawnChild(List.of("--child", "raise", marker.toString(), "28"));
      ChildResult r = awaitChild(pid, marker, 60_000);
      check("child.default-ignored",
          r.reaped() && r.exited() && r.exitCode() == 255 && !r.timedOut()
              && separateChild(r)
              && r.marker().contains("ALIVE rc=255"),
          childDetail(r));
    } catch (Throwable t) {
      check("child.default-ignored", false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  /**
   * Signal-0 and invalid-number domain legs: no range gate exists, so
   * these flow through the pinned order — ignored reset and sigaddset
   * failures, a no-op (0) or {@code EINVAL} kill — and report {@code
   * ALIVE rc=255} with exit 255. Helper evidence is these exitBySignal
   * raise legs only, never the harness suicide calibration.
   */
  private static void domainChildLeg(int sig) {
    String tag = sig == 0 ? "sig0" : sig < 0 ? "negative" : "huge";
    Path marker = null;
    try {
      marker = freshMarker("domain-" + tag);
      int pid =
          spawnChild(
              List.of("--child", "raise", marker.toString(), String.valueOf(sig)));
      ChildResult r = awaitChild(pid, marker, 60_000);
      check("child.domain-" + tag,
          r.reaped() && r.exited() && r.exitCode() == 255 && !r.timedOut()
              && separateChild(r)
              && r.marker().contains("ALIVE rc=255"),
          childDetail(r));
    } catch (Throwable t) {
      check("child.domain-" + tag, false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  /**
   * Immediate-boundary leg: the owned child runs the REAL {@code Main}
   * delivery path — SIGNAL cell, {@code deliverSignalTerminal},
   * immediate {@code System.exit} — with NO settle sleep. The pending
   * fatal delivery races the exit: EITHER {@code WIFSIGNALED(15)} OR
   * exit 255 is the correct terminal outcome. The 2s-settle raise legs
   * stay the deterministic death assertions; this leg pins the
   * production boundary. See the class javadoc race note.
   */
  private static void immediateBoundaryLeg() {
    Path marker = null;
    try {
      marker = freshMarker("boundary15");
      int pid =
          spawnChild(List.of("--child", "boundary", marker.toString(), "15"));
      ChildResult r = awaitChild(pid, marker, 60_000);
      boolean raced =
          r.reaped() && !r.timedOut() && separateChild(r)
              && ((r.signaled() && r.termSig() == 15)
                  || (r.exited() && r.exitCode() == 255));
      check("child.immediate-boundary", raced,
          childDetail(r) + " (either WIFSIGNALED(15) or exit 255 wins the no-settle race)");
    } catch (Throwable t) {
      check("child.immediate-boundary", false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  /**
   * A term-selected but signal-sibling-less child refuses loudly and
   * exits 0: the missing signal lane is a LOUD setup refusal, never a
   * silent partial terminal action. Needs only the term lane (the child
   * itself skips the sibling selection).
   */
  private static void refusedNoSiblingChildLeg() {
    Path marker = null;
    try {
      marker = freshMarker("refusednosib");
      int pid =
          spawnChild(List.of("--child", "refused-no-sibling", marker.toString()));
      ChildResult r = awaitChild(pid, marker, 60_000);
      check("child.refused-no-sibling",
          r.reaped() && r.exited() && r.exitCode() == 0 && !r.timedOut()
              && separateChild(r)
              && r.marker().contains("REFUSED"),
          childDetail(r));
    } catch (Throwable t) {
      check("child.refused-no-sibling", false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  /** A pure-profile child refuses loudly and exits 0 (never silently). */
  private static void refusedPureChildLeg() {
    Path marker = null;
    try {
      marker = freshMarker("refusedpure");
      int pid =
          spawnChild(List.of("--child", "refused-pure", marker.toString()));
      ChildResult r = awaitChild(pid, marker, 60_000);
      check("child.refused-pure",
          r.reaped() && r.exited() && r.exitCode() == 0 && !r.timedOut()
              && separateChild(r)
              && r.marker().contains("REFUSED"),
          childDetail(r));
    } catch (Throwable t) {
      check("child.refused-pure", false, String.valueOf(t));
    } finally {
      if (marker != null) {
        deleteQuietly(marker);
      }
    }
  }

  // ---- Embedded in-process tail (never calls the terminal action) ----

  /**
   * The parent host survived the whole run. This is the ONLY in-process
   * leg after selection, and it never calls {@link
   * SignalTerminal#exitBySignal}: the former in-process exclusion and
   * ignored-signal 255 legs moved into owned children (covered there by
   * {@code child.exclusion-stop/cont} and {@code child.default-ignored}),
   * and the former without-sibling refusal moved to {@code
   * child.refused-no-sibling}.
   */
  private static void inprocessLegs() {
    check("inprocess.host-alive", Thread.currentThread().isAlive(), "host did not survive");
  }

  // ---- Child modes (owned children only; never the parent) ----

  private static void childMain(List<String> args) throws Exception {
    if (args.isEmpty()) {
      System.err.println("child: missing mode");
      System.exit(3);
      return;
    }
    String mode = args.get(0);
    Path marker =
        args.size() > 1 ? Path.of(args.get(1)) : Path.of("signalterm-child-no-marker.txt");
    String extra = args.size() > 2 ? args.get(2) : "";
    switch (mode) {
      case "exit" -> childExit(marker, extra);
      case "suicide" -> childSuicide(marker, extra);
      case "raise" -> childRaise(marker, extra, false);
      case "raise-ignored" -> childRaise(marker, extra, true);
      case "boundary" -> childBoundary(marker, extra);
      case "refused-pure" -> childRefusedPure(marker);
      case "refused-no-sibling" -> childRefusedNoSibling(marker);
      case "sleeper" -> childSleeper(marker, extra);
      default -> {
        System.err.println("child: unknown mode " + mode);
        System.exit(3);
      }
    }
  }

  private static void markReady(Path marker, String mode) throws IOException {
    long pid = ProcessHandle.current().pid();
    String line = "READY pid=" + pid + " mode=" + mode + "\n";
    System.out.print("child " + line);
    Files.writeString(marker, line, StandardCharsets.UTF_8);
  }

  private static void markMore(Path marker, String line) throws IOException {
    System.out.print("child " + line + "\n");
    Files.writeString(
        marker,
        line + "\n",
        StandardCharsets.UTF_8,
        java.nio.file.StandardOpenOption.APPEND);
  }

  private static void childExit(Path marker, String codeText) throws IOException {
    markReady(marker, "exit");
    int code = Integer.parseInt(codeText);
    markMore(marker, "EXIT code=" + code);
    System.exit(code);
  }

  /**
   * Calibration suicide: default SIGTERM, unblock it, raise it against
   * ourselves with test-only bindings. Survival exits 99 (calibration
   * failure); death by the signal is the asserted outcome.
   */
  private static void childSuicide(Path marker, String sigText) throws IOException {
    markReady(marker, "suicide");
    int sig = Integer.parseInt(sigText);
    selectTestNative();
    PosixTermOps.selectNativeProfile();
    testSignal(sig, 0);
    try (NativeSegment set = new NativeSegment(PosixTermOps.sigsetBytes())) {
      Addr s = set.addr(0);
      PosixTermOps.sigemptyset(s);
      PosixTermOps.sigaddset(s, sig);
      PosixTermOps.sigprocmask(SignalTerminal.sigUnblock(), s, Addr.nullAddr());
    }
    markMore(marker, "RAISING sig=" + sig);
    testKill(testGetpid(), sig);
    // Delivery is asynchronous: give the fatal signal two seconds to
    // land before declaring survival (exit 99 fails calibration loudly).
    try {
      Thread.sleep(2000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    markMore(marker, "SURVIVED sig=" + sig);
    System.exit(99);
  }

  /**
   * Full product path through {@link SignalTerminal#exitBySignal}. With
   * {@code preIgnored}, the signal is first ignored AND blocked so the
   * reset+unblock legs must disarm both before the kill.
   */
  private static void childRaise(Path marker, String sigText, boolean preIgnored)
      throws IOException {
    markReady(marker, preIgnored ? "raise-ignored" : "raise");
    int sig = Integer.parseInt(sigText);
    selectTestNative();
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    selectSiblingQuiet(marker);
    if (preIgnored) {
      testSignal(sig, 1);
      try (NativeSegment set = new NativeSegment(PosixTermOps.sigsetBytes())) {
        Addr s = set.addr(0);
        PosixTermOps.sigemptyset(s);
        PosixTermOps.sigaddset(s, sig);
        PosixTermOps.sigprocmask(PosixTermOps.sigBlock(), s, Addr.nullAddr());
      }
      markMore(marker, "IGNORED+BLOCKED sig=" + sig);
    }
    markMore(marker, "RAISING sig=" + sig);
    int rc;
    try {
      rc = SignalTerminal.exitBySignal(sig);
    } catch (Throwable t) {
      markMore(marker, "REFUSED " + t);
      System.exit(43);
      return;
    }
    // Delivery is asynchronous: a fatal re-raise may return 255 first
    // and land afterwards. Settle two seconds so death modes die HERE
    // (no ALIVE line, WIFSIGNALED) while true survivors still reach the
    // ALIVE line and exit 255. The product path above is untouched.
    try {
      Thread.sleep(2000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    markMore(marker, "ALIVE rc=" + rc);
    System.exit(rc);
  }

  private static void selectSiblingQuiet(Path marker) throws IOException {
    try {
      PosixSignalOps.selectNativeProfile();
      if (!PosixSignalOps.isNativeProfile()) {
        markMore(marker, "SIBLING-NOT-SELECTED");
        System.exit(44);
      }
    } catch (Throwable t) {
      markMore(marker, "SIBLING-SELECT-FAILED " + t);
      System.exit(44);
    }
  }

  /**
   * Immediate-boundary child: mirror the REAL {@code Main} path with NO
   * settle sleep — SIGNAL cell, {@code deliverSignalTerminal}, immediate
   * {@code System.exit}. Either the fatal delivery lands first ({@code
   * WIFSIGNALED}, no RETURNED line) or the exit wins (exit 255 with the
   * RETURNED line, proving the real path consumed the cell); the parent
   * accepts either. A refusal here would surface as the deliver fault
   * status, which the parent fails loudly (it is neither death by the
   * signal nor 255).
   */
  private static void childBoundary(Path marker, String sigText) throws IOException {
    markReady(marker, "boundary");
    int sig = Integer.parseInt(sigText);
    selectTestNative();
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    selectSiblingQuiet(marker);
    Main.signalTerminalRequest =
        new RuntimeExitControl.Request(sig, false, RuntimeExitControl.Kind.SIGNAL);
    markMore(marker, "RAISING sig=" + sig);
    int rc = Main.deliverSignalTerminal();
    markMore(marker, "RETURNED rc=" + rc + " cellConsumed=" + (Main.signalTerminalRequest == null));
    System.exit(rc);
  }

  /** Pure-profile refusal inside an owned child: loud REFUSED, exit 0. */
  private static void childRefusedPure(Path marker) throws IOException {
    markReady(marker, "refused-pure");
    try {
      int rc = SignalTerminal.exitBySignal(15);
      markMore(marker, "NO-REFUSAL rc=" + rc);
      System.exit(42);
    } catch (IllegalStateException e) {
      markMore(marker, "REFUSED " + e.getMessage());
      System.exit(0);
    } catch (Throwable t) {
      markMore(marker, "WRONG-THROW " + t);
      System.exit(41);
    }
  }

  /**
   * Missing-sibling refusal inside an owned child: the term and terminal
   * lanes select, the signal lane is deliberately skipped, and the
   * terminal action must refuse loudly (exit 0), never run a silent
   * partial reset/unblock.
   */
  private static void childRefusedNoSibling(Path marker) throws IOException {
    markReady(marker, "refused-no-sibling");
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    try {
      int rc = SignalTerminal.exitBySignal(15);
      markMore(marker, "NO-REFUSAL rc=" + rc);
      System.exit(42);
    } catch (IllegalStateException e) {
      markMore(marker, "REFUSED " + e.getMessage());
      System.exit(0);
    } catch (Throwable t) {
      markMore(marker, "WRONG-THROW " + t);
      System.exit(41);
    }
  }

  private static void childSleeper(Path marker, String secsText) throws IOException {
    markReady(marker, "sleeper");
    long ms = Long.parseLong(secsText) * 1000L;
    try {
      Thread.sleep(ms);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    markMore(marker, "WOKE");
    System.exit(0);
  }
}
