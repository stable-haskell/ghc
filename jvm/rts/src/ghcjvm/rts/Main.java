// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.locks.LockSupport;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * The launcher for the Goal 0022 corpus protocol.
 *
 * <pre>
 * java -cp ghc-jvm-rts.jar ghcjvm.rts.Main [--stack-limit SLOTS] [--fuel N]
 *     [--check-live-extent] [--stats] [--link-only] PROGRAM.jar Module.entry N
 * java -cp ghc-jvm-rts.jar ghcjvm.rts.Main [--stack-limit SLOTS] [--fuel N]
 *     [--check-live-extent] [--stats] [--link-only] --io PROGRAM.jar Module.main
 * </pre>
 *
 * <p>{@code --link-only} links and loads the program, then exits without
 * running it; the driver uses it to refuse a program at build time.
 *
 * <p>Without {@code --io}, {@code entry} must take one {@code Int#} and return
 * one. The launcher links the program, pushes a stop frame, passes {@code N}
 * in the first word register, runs the dispatcher, and prints the result in
 * decimal.
 *
 * <p>{@code --io} runs {@code Main.main} as {@code IO ()}. The entry takes one
 * zero-width state token and returns one lifted value. The launcher passes no
 * {@code Int#} and does not print that value. This is target-defined. It is
 * not {@code runMainIO}. Bytes the program writes go to file descriptor 1;
 * this path does not print them itself.
 *
 * <p>Exit status (Abi): 0 success; 1 uncaught Haskell exception
 * ({@link TopHandler}, GHC's {@code exit 1}); 2 usage; 3 link refused; 4
 * runtime fault, including an uncaught stack-limit overflow; 5 a class or
 * manifest failed its checks. Manifest and link-time host failures stay on
 * 3 or 5 (RC-9/RC-10/L20-2).
 *
 * <p>Every exit path flushes {@code System.out} and {@code System.err} via
 * {@link #hsExit} before the status is returned. That is the launcher's
 * own Java streams only (decimal results, diagnostics, usage); it is not
 * GHC's {@code hs_exit}, which runs the Haskell {@code flushStdHandles}
 * action over the {@code stdout}/{@code stderr} Handle buffers. Flushing
 * the Haskell Handles is H3's job (XU-D5); until then a block-buffered
 * {@code putStr} to a pipe is still lost at exit. Device writes
 * (FdWrite/DeviceWrite) are unbuffered host streams and need no flush.
 */
public final class Main {
  private Main() {}

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  /**
   * Flush the launcher's own {@code System.out} and {@code System.err}
   * (decimal results, diagnostics, usage) on every exit path and return
   * the status unchanged. Java streams only: the Haskell
   * {@code stdout}/{@code stderr} Handle buffers are flushed by H3's
   * {@code flushStdHandles}, not here.
   */
  static int hsExit(int status) {
    System.out.flush();
    System.err.flush();
    return status;
  }

  static int run(String[] argv) {
    int stackLimit = Abi.DEFAULT_STACK_LIMIT;
    long fuel = Abi.DEFAULT_FUEL;
    boolean checking = false;
    boolean stats = false;
    boolean linkOnly = false;
    boolean io = false;
    String profile = "pure";
    int i = 0;
    try {
      for (; i < argv.length && argv[i].startsWith("--"); i++) {
        switch (argv[i]) {
          case "--stack-limit" -> stackLimit = Integer.parseInt(argv[++i]);
          case "--fuel" -> fuel = Long.parseLong(argv[++i]);
          case "--check-live-extent" -> checking = true;
          case "--stats" -> stats = true;
          case "--link-only" -> linkOnly = true;
          case "--io" -> io = true;
          case "--profile" -> profile = argv[++i];
          default -> {
            return hsExit(usage("unknown option " + argv[i]));
          }
        }
      }
    } catch (NumberFormatException | ArrayIndexOutOfBoundsException e) {
      return hsExit(usage("bad option value"));
    }
    if (!profile.equals("pure") && !profile.equals("native")) {
      return hsExit(usage("profile must be pure|native"));
    }
    // Explicit profile choice only: pure (default) selects nothing, native
    // binds the four lanes once on the startup thread, before link and long
    // before any capability exists. A selection failure is an environment
    // failure (fail-closed gates, missing libc), never a silent pure run.
    if (profile.equals("native")) {
      try {
        NativeBootstrap.selectNative();
      } catch (IllegalStateException e) {
        System.err.println("ghc-jvm: native profile selection failed: " + e.getMessage());
        return hsExit(Abi.EXIT_LOAD);
      }
    }
    if (io) {
      if (argv.length - i != 2) {
        return hsExit(usage("expected PROGRAM.jar Module.main"));
      }
    } else if (argv.length - i != 3) {
      return hsExit(usage("expected PROGRAM.jar Module.entry N"));
    }
    String jar = argv[i];
    String entry = argv[i + 1];
    long n = 0;
    if (!io) {
      try {
        n = Long.parseLong(argv[i + 2]);
      } catch (NumberFormatException e) {
        return hsExit(usage("N must be a decimal Int#"));
      }
    }
    int dot = entry.lastIndexOf('.');
    if (dot <= 0 || dot == entry.length() - 1) {
      return hsExit(usage("entry must be Module.name"));
    }
    Info entryInfo;
    Linker linker;
    try {
      linker = new Linker(readJar(jar));
      if (io) {
        entryInfo = linker.link(entry.substring(0, dot), entry.substring(dot + 1), 1, List.of(), List.of("lifted"));
      } else {
        entryInfo = linker.link(entry.substring(0, dot), entry.substring(dot + 1), 1, List.of("int"), List.of("int"));
      }
    } catch (Linker.Refused e) {
      System.err.println("ghc-jvm: link refused: " + e.getMessage());
      return hsExit(Abi.EXIT_LINK);
    } catch (Loader.Rejected | Json.Refused | IOException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return hsExit(Abi.EXIT_LOAD);
    } catch (LinkageError e) {
      // Residual host linkage failures during link (not the run path) stay on
      // the typed exit-5 contract; Loader.load already maps most of these.
      System.err.println("ghc-jvm: load failed: " + e);
      return hsExit(Abi.EXIT_LOAD);
    } catch (StackOverflowError e) {
      // Deep module graphs must be work-listed (RC-10); a residual host overflow
      // at link time is still a load failure, never an undocumented exit 1.
      System.err.println("ghc-jvm: load failed: host StackOverflowError while linking");
      return hsExit(Abi.EXIT_LOAD);
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: load failed: " + e);
      return hsExit(Abi.EXIT_LOAD);
    }
    if (linkOnly) {
      return hsExit(Abi.EXIT_OK);
    }
    if (io) {
      return hsExit(runIo(jar, entryInfo, fuel, stackLimit, checking, stats, linker));
    }
    Fiber f;
    try {
      f = new Fiber(fuel, stackLimit, checking);
    } catch (IllegalArgumentException e) {
      return hsExit(usage(e.getMessage()));
    }
    if (!f.reserve(0, 1)) {
      System.err.println("ghc-jvm: fault: " + f.faultMessage());
      return hsExit(Abi.EXIT_FAULT);
    }
    if (io) {
      f.pushInfo(Stop.frame(0, 1));
    } else {
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = n;
    }
    f.next = entryInfo;
    int status;
    try {
      status = Dispatcher.run(f);
    } catch (StackOverflowError e) {
      System.err.println("ghc-jvm: fault: host StackOverflowError, which ADR 0012 forbids");
      return hsExit(Abi.EXIT_FAULT);
    } catch (RuntimeException | Error e) {
      System.err.println("ghc-jvm: fault: " + e);
      return hsExit(Abi.EXIT_FAULT);
    }
    if (stats) {
      System.err.println("ghc-jvm: yields=" + f.yields + " frames=" + f.framesPushed);
    }
    if (status != Abi.DONE) {
      return hsExit(classify(f, status, jarBase(jar)));
    }
    if (!io) {
      System.out.println(f.w[0]);
    }
    return hsExit(Abi.EXIT_OK);
  }

  /** Mutable outcome of one --io bootstrap attempt (Goal 0024 D2/D5). */
  private static final class IoOutcome {
    boolean owned;
    Throwable loopCause;
    boolean guardBreach;
    boolean saved;
    boolean snapshotFailed;
    String snapshotDiag;
    int lastReturned;
    FiberState state;
    String fault;
    boolean uncaught;
    Object payload;
    final java.util.List<String> cleanupDiags = new java.util.ArrayList<>();
  }

  /**
   * Bootstrap event attach (sched-repair review). Returns 0 on success.
   * Checked and unchecked attach faults (selector/provider init throws
   * either) map to the typed status-4 diagnostic path — never an uncaught
   * host trace. On failure, acquired services are closed through the
   * existing {@link Scheduler#shutdown} (safe pre-root: null-guarded
   * services, empty registry); the primary diagnostic is preserved if
   * cleanup also fails. A failed {@code NioWait} constructor's unpublished
   * partial resources are its own constructor repair, not Main's.
   * Package-visible for {@code MainAttachCheck}.
   */
  static int attachEvents(Scheduler s) {
    try {
      StartupEvents.attach(s);
      return 0;
    } catch (java.io.IOException e) {
      return attachFailed(s, "event manager unavailable: " + e.getMessage());
    } catch (RuntimeException | Error e) {
      return attachFailed(s, "event manager unavailable: " + e);
    }
  }

  private static int attachFailed(Scheduler s, String detail) {
    System.err.println("ghc-jvm: fault: " + detail);
    if (s != null) {
      try {
        s.shutdown();
      } catch (Throwable t) {
        System.err.println("ghc-jvm: cleanup failed during event attach: " + t);
      }
    }
    return Abi.EXIT_FAULT;
  }

  /**
   * Synthetic single-capability --io bootstrap (Goal 0024 D2/D3-final/D4/
   * D5). Builds Scheduler(1), spawns the configured root, runs the guarded
   * self-binding stepCapability(0) loop (100000-step cap), snapshots the
   * outcome BEFORE cleanup, then drains/shuts down under the owned carrier
   * only. No pre-bind, step(), runUntilIdle, or pump. Outer-finally always
   * unbinds; bind conflicts never drain another owner. Package-visible for
   * {@code MainAttachCheck}.
   */
  static int runIo(
      String jar, Info entryInfo, long fuel, int stackLimit, boolean checking, boolean stats,
      Linker linker) {
    Scheduler s;
    try {
      s = new Scheduler(1);
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: fault: " + e);
      return Abi.EXIT_FAULT;
    }
    // Goal 0024 weak family: the snapshot taker reads program statics
    // from the attached linker. (The non-io path has no Scheduler, so
    // weak passes need --io context; explicit finalize stays available.)
    s.attachProgram(linker);
    Fiber f;
    try {
      // Explicit startup binding (H1-startup honesty): no bound-task
      // machinery exists yet, so the startup root is unbound. Recorded
      // deviation D-STARTUP-BIND: a native threaded main IS bound
      // (RtsMain:74-77, RtsAPI:563-564, Schedule:2696-2705).
      f = s.newRoot(0, fuel, stackLimit, checking, entryInfo, false);
    } catch (IllegalArgumentException e) {
      return usage(e.getMessage());
    }
    // Root validated first: invalid fuel/stack-limit returns usage before
    // any event resource exists (sched-repair review). Attach faults map
    // to the typed status-4 path with bootstrap cleanup.
    int attached = attachEvents(s);
    if (attached != 0) {
      return attached;
    }
    IoOutcome o = new IoOutcome();
    try {
      try {
        int steps = 0;
        try {
          boolean more = false;
          while (steps < 100000 && (more = s.stepCapability(0))) {
            steps++;
          }
          // SAFE-foreign rootdrive: the step loop ends when no run-queue
          // work remains, but the root may be BLOCKED on a live foreign
          // lane whose completion re-enqueues it. Wait (drain + re-step)
          // until the root is terminal; any other idle-nonterminal root
          // still faults at mapping below.
          while (steps < 100000 && !more && waitForeignRoot(s, f)) {
            while (steps < 100000 && (more = s.stepCapability(0))) {
              steps++;
            }
          }
          if (steps >= 100000 && more && !s.caps.get(0).runq.isEmpty()) {
            // 100000 successes executed with work still pending: breach without
            // executing step 100001 (SR1; frozen cap is exactly 100000).
            o.guardBreach = true;
          }
        } catch (Throwable t) {
          o.loopCause = t;
        }
        if (ownedBySelf(s)) {
          try {
            takeSnapshot(s, f, o);
            o.saved = true;
          } catch (Throwable t) {
            o.snapshotFailed = true;
            o.snapshotDiag = "snapshot failed: " + t;
          }
        }
      } finally {
        boolean owned = ownedBySelf(s);
        o.owned = owned;
        if (owned) {
          if (!o.saved) {
            try {
              takeSnapshot(s, f, o);
              o.saved = true;
            } catch (Throwable t) {
              o.snapshotFailed = true;
              o.snapshotDiag = "snapshot failed: " + t;
            }
          }
          try {
            s.drainOwnerInbox(s.caps.get(0));
          } catch (Throwable t) {
            o.cleanupDiags.add("drain failed: " + t);
          }
          try {
            s.shutdown();
          } catch (Throwable t) {
            o.cleanupDiags.add("shutdown failed: " + t);
          }
        }
      }
      return mapIoOutcome(jar, f, o, stats);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * One foreign-wait beat for a run-queue-idle root. Returns true when
   * the root is BLOCKED on a live foreign lane (row-specific until a
   * generic pending registry exists) after draining the owner inbox,
   * so the caller re-steps; false otherwise. The wait ends when the
   * lane completes (re-enqueue), faults (DONE via owner cleanup), or
   * dies (DONE via owner cleanup). No product timeout is invented
   * here: bounding a stuck launch is the external driver's job
   * (process timeouts, supervision caps), not product semantics, and
   * the first-use bind path (library load plus probes) is cold work
   * the product must not pretend is bounded. Runs on the bound
   * carrier; the drain is owner-legal. Package-visible test seam.
   */
  static boolean waitForeignRoot(Scheduler s, Fiber f) {
    // Scheduler-owned fd/safeio pending holds an idle NONTERMINAL root only:
    // a DONE root with a never-ready forked child must still complete
    // (shutdown detaches the children); otherwise Main would wait
    // forever past main completion. Unrelated schedulers' requests
    // never hold this root (hasPendingFor is scheduler-scoped).
    boolean waiting;
    synchronized (RtsLock.LOCK) {
      waiting =
          (f.state == FiberState.BLOCKED
                  && (f.blockedOn instanceof StrerrorOps.StrerrorLane
                      || f.blockedOn instanceof FdWaitOps.FdWaitLane
                      || f.blockedOn instanceof SafeIoOps.SafeIoLane))
              || (f.state != FiberState.DONE && FdWaitOps.hasPendingFor(s))
              || (f.state != FiberState.DONE && SafeIoOps.hasPendingFor(s));
    }
    if (!waiting) {
      return false;
    }
    LockSupport.parkNanos(1_000_000L);
    s.drainOwnerInbox(s.caps.get(0));
    return true;
  }

  /** D2 snapshot: raw status + state + fault + uncaught evidence, pre-cleanup. */
  private static void takeSnapshot(Scheduler s, Fiber f, IoOutcome o) {
    o.lastReturned = s.rootDispatchStatus(f);
    o.state = f.state;
    o.fault = f.faultMessage();
    o.uncaught = TopHandler.isUncaughtHaskell(f);
    o.payload = f.raised == null ? null : f.raised.payload();
  }

  /**
   * Map the snapshot to a process status (Goal 0024 D2/D5). Loop/guard cause
   * wins; snapshot failure counts cleanup-phase; a retry-captured primary
   * survives snapshot-failure-ever (SR4) while failure-ever still turns a
   * clean 0 into 4. Unsaved-at-mapping is never inferred clean.
   */
  private static int mapIoOutcome(String jar, Fiber f, IoOutcome o, boolean stats) {
    if (stats) {
      System.err.println("ghc-jvm: yields=" + f.yields + " frames=" + f.framesPushed);
    }
    int exit;
    if (!o.owned) {
      System.err.println("ghc-jvm: fault: bind conflict on cap0");
      exit = Abi.EXIT_FAULT;
    } else if (o.loopCause != null) {
      exit = mapLoopCause(o.loopCause);
    } else if (o.guardBreach) {
      System.err.println("ghc-jvm: fault: step guard breach: over 100000 successful steps");
      exit = Abi.EXIT_FAULT;
    } else if (!o.saved) {
      System.err.println(
          "ghc-jvm: fault: " + (o.snapshotDiag == null ? "snapshot unsaved" : o.snapshotDiag));
      exit = Abi.EXIT_FAULT;
    } else if (o.lastReturned == Abi.DONE
        && o.state == FiberState.DONE
        && o.fault == null
        && !o.uncaught) {
      exit = Abi.EXIT_OK;
    } else if (o.uncaught) {
      System.err.print(TopHandler.report(jarBase(jar), o.payload));
      exit = Abi.EXIT_UNCAUGHT;
    } else if (o.fault != null) {
      System.err.println("ghc-jvm: fault: " + o.fault);
      exit = Abi.EXIT_FAULT;
    } else if (o.lastReturned == Abi.FAULT) {
      System.err.println("ghc-jvm: fault: bare FAULT");
      exit = Abi.EXIT_FAULT;
    } else {
      System.err.println(
          "ghc-jvm: fault: root idle nonterminal: status=" + o.lastReturned + " state=" + o.state);
      exit = Abi.EXIT_FAULT;
    }
    if (o.snapshotFailed && o.snapshotDiag != null) {
      o.cleanupDiags.add(o.snapshotDiag);
    }
    if (exit == Abi.EXIT_OK && (o.snapshotFailed || !o.cleanupDiags.isEmpty())) {
      System.err.println("ghc-jvm: fault: startup clean but cleanup failed");
      exit = Abi.EXIT_FAULT;
    }
    for (String d : o.cleanupDiags) {
      System.err.println("ghc-jvm: cleanup: " + d);
    }
    return exit;
  }

  /** F7 ownership check via existing fields only; shared normal/finally guardrail. */
  private static boolean ownedBySelf(Scheduler s) {
    return s.caps.get(0).carrier == Thread.currentThread();
  }

  /** D3/D5 loop-cause mapping: bind conflict, host Error (SOE kept), or seam fault. */
  private static int mapLoopCause(Throwable t) {
    if (t instanceof IllegalStateException) {
      System.err.println("ghc-jvm: fault: bind conflict on cap0");
      return Abi.EXIT_FAULT;
    }
    if (t instanceof StackOverflowError) {
      System.err.println("ghc-jvm: fault: host StackOverflowError, which ADR 0012 forbids");
      return Abi.EXIT_FAULT;
    }
    System.err.println("ghc-jvm: fault: " + t);
    return Abi.EXIT_FAULT;
  }

  /**
   * Map a finished fiber to a process status. An uncaught Haskell exception
   * takes the top-handler path (exit 1). Anything else is an RTS fault (exit 4).
   */
  static int classify(Fiber f, int status, String prog) {
    if (status == Abi.DONE) {
      System.out.println(f.w[0]);
      return hsExit(Abi.EXIT_OK);
    }
    if (TopHandler.isUncaughtHaskell(f)) {
      System.err.print(TopHandler.report(prog, f.raised.payload()));
      return hsExit(Abi.EXIT_UNCAUGHT);
    }
    System.err.println("ghc-jvm: fault: " + f.faultMessage());
    return hsExit(Abi.EXIT_FAULT);
  }

  /** Basename of the program jar, without {@code .jar}, for {@code errorBelch}. */
  static String jarBase(String path) {
    int slash = Math.max(path.lastIndexOf('/'), path.lastIndexOf('\\'));
    String base = slash >= 0 ? path.substring(slash + 1) : path;
    if (base.endsWith(".jar")) {
      base = base.substring(0, base.length() - 4);
    }
    return base.isEmpty() ? "ghc-jvm" : base;
  }

  private static int usage(String message) {
    System.err.println("ghc-jvm: " + message);
    System.err.println(
        "usage: ghcjvm.rts.Main [--stack-limit SLOTS] [--fuel N] [--check-live-extent] [--stats] [--link-only] [--io] [--profile pure|native] PROGRAM.jar Module.entry N");
    return hsExit(Abi.EXIT_USAGE);
  }

  static Map<String, byte[]> readJar(String path) throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jf = new JarFile(path)) {
      Enumeration<JarEntry> entries = jf.entries();
      while (entries.hasMoreElements()) {
        JarEntry e = entries.nextElement();
        if (!e.isDirectory()) {
          try (var in = jf.getInputStream(e)) {
            files.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return files;
  }
}
