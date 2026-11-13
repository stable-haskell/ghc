// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Test-only driver for the scheduling-accept --io corpus plus the
 * deterministic timer-pump suites.
 *
 * <p>STATUS: source-ready, capture-owed (corpus); runnable now
 * (deterministic suites). Each corpus probe runs through the real
 * production launcher ({@code ghcjvm.rts.Main --io PROGRAM.jar
 * Main.probeX}), the H1/mythreadid argv shape plus the FFM
 * native-access grant the fd-wait legs require ({@link
 * #NATIVE_ACCESS_GRANT}), and stdout bytes are compared exactly.
 * EOF-profile probes run with stdin from {@code
 * /dev/null}; the wakeup probe runs with stdin a live-empty pipe fed
 * one byte after the stderr ready marker ({@link #WAKEUP_FEED}). A
 * missing program jar refuses loudly (integrator-owned FE/JSTG
 * capture window); nothing is skipped and no empty row set is ever
 * returned.
 *
 * <p>Post-pump: {@code runIo} holds a run-queue-idle nonterminal
 * root across timer waits (the R5 {@code waitForeignRoot}
 * owned-handle scan), so the timer and timer-handoff legs complete
 * to their pinned bytes. {@link #isTimerPumpFault} still matches
 * the {@code root idle nonterminal} signature, now as a pump
 * REGRESSION (fail, never refuse-as-blocked, never a vacuous pass).
 *
 * <p>The wakeup feed is bounded synchronization, not timing: the
 * fixture writes {@code RDY} {@code \n} to stderr strictly before
 * the wait, and the feeder feeds only after observing the marker
 * (slow-start immune; the run wall cap bounds a marker that never
 * arrives). No fixed sleep anywhere on this path. Scope: the feed
 * proves feed-after-marker, NOT park-before-readiness (a byte that
 * lands before {@code waitRead#} executes observes ready without
 * parking, with identical bytes). Parked-state observation needs an
 * RTS-emitted park-registration event: product-owned, open gap.
 *
 * <p>Collection is hang-bounded: stdout drains on a daemon thread
 * while the driver waits with a wall cap, so a stuck child (a missed
 * wakeup, a wedged launcher) kills and fails instead of wedging the
 * driver past its timeout. On the feed path the feeder owns stderr
 * (marker scan, then rest-drain until EOF).
 *
 * <p>Deterministic suites ({@code pumpMechanism*} / {@code
 * pumpContract*}): VIRTUAL timers with exact scheduler stepping, no
 * sleeps. The mechanism suite proves idle-then-wake-then-observe,
 * never-early firing, cancel release, and DONE quiesce at the
 * scheduler level. The contract suite probes the production {@code
 * Main.waitForeignRoot} beat directly: hold on a pending owned
 * timer, release on DONE roots and cancelled timers. Same package
 * as the RTS, so the production beat is exercised, not mirrored.
 *
 * <p>RTS linkage: the deterministic suites use the RTS ({@code
 * Scheduler}, {@code TimerService}, {@code Delay}, {@code MVar},
 * {@code Main}), so narrow {@code javac} compiles this file with
 * the built RTS classes on the classpath. The --io legs still drive
 * the shipped launcher as a subprocess and cannot drift from it.
 */
public final class W1SchedAcceptBridge {
  private W1SchedAcceptBridge() {}

  /** Substring the launcher prints when an idle root never went terminal. */
  public static final String TIMER_PUMP_FAULT = "root idle nonterminal";

  /**
   * FFM native-access grant carried on every child argv: {@link FdWaitOps}
   * binds {@code poll(2)}/{@code select(2)} through the Foreign Function
   * &amp; Memory API, which refuses without this flag, so the stdin and
   * wakeup legs need it. The sched/timer/handoff/leftover legs never touch
   * FFM and ignore the grant. Pure profile throughout: no leg needs
   * {@code --profile native} (H1 writes, the belch row, timers, and MVars
   * are all pure-profile paths).
   */
  public static final String NATIVE_ACCESS_GRANT = "--enable-native-access=ALL-UNNAMED";

  /** Bytes of one launcher run: exit status, raw stdout, decoded stderr tail. */
  public record RunResult(int exit, byte[] stdout, String stderr) {}

  /**
   * Matches the known pre-pump timer fault in launcher stderr. Positive
   * only on the exact {@link #TIMER_PUMP_FAULT} substring; every other
   * stderr (empty, other faults, usage) is not a pump fault.
   */
  public static boolean isTimerPumpFault(String stderr) {
    return stderr != null && stderr.contains(TIMER_PUMP_FAULT);
  }

  /** Exact byte equality; any deviation fails closed with both sides shown. */
  public static void expectBytes(String name, byte[] want, byte[] got) {
    if (!Arrays.equals(want, got)) {
      throw new AssertionError("FAIL " + name + ": stdout mismatch: want="
          + escape(want) + " got=" + escape(got));
    }
  }

  /** Quote bytes for failure detail (ASCII printable as-is, else octal). */
  static String escape(byte[] bytes) {
    StringBuilder out = new StringBuilder("\"");
    for (byte b : bytes) {
      int c = b & 0xFF;
      if (c >= 0x20 && c < 0x7F) {
        out.append((char) c);
      } else {
        out.append(String.format("\\%03o", c));
      }
    }
    return out.append('"').toString();
  }

  /**
   * Stdin source with EOF already present. Prefers {@code /dev/null};
   * where it is absent (restricted sandboxes) falls back to a fresh
   * empty temp file, which is equally EOF-ready: {@code poll} reports
   * regular files at EOF readable just like {@code /dev/null}, and
   * neither yields bytes.
   */
  public static File stdinEof() throws IOException {
    File devNull = new File("/dev/null");
    if (devNull.isFile()) {
      return devNull;
    }
    Path tmp = Files.createTempFile("schedaccept-stdin-", ".eof");
    tmp.toFile().deleteOnExit();
    return tmp.toFile();
  }

  /**
   * Ready-synced stdin feed for the wakeup probe: one byte written
   * down a live-empty pipe only after the child's stderr ready
   * marker is observed, then stdin closed. Causal order, no fixed
   * sleep; the run wall cap bounds a marker that never arrives.
   * Scope: feed-after-marker only. Whether {@code waitRead#} had
   * parked before the byte's arrival is unobserved from outside the
   * child (no RTS park event exists on stderr); the parked-state
   * handshake is an open product-owned gap, not claimed here.
   *
   * @param marker stderr bytes the child writes strictly before the
   *     parked wait (pinned {@code RDY\n})
   * @param value the stdin byte fed after the marker (pinned {@code 'x'})
   */
  public record FeedSpec(byte[] marker, byte value) {}

  /** The pinned wakeup feed: stdin {@code 'x'} after stderr {@code RDY\n}. */
  public static final FeedSpec WAKEUP_FEED =
      new FeedSpec(new byte[] {(byte) 'R', (byte) 'D', (byte) 'Y', (byte) '\n'}, (byte) 'x');

  /** Join cap for each stream-drain thread after the child settles. */
  private static final long DRAIN_JOIN_MS = 10_000L;

  private static void requireProgramJar(String programJar, String entry) {
    if (programJar == null || !Files.isRegularFile(Path.of(programJar))) {
      throw new AssertionError("FAIL scheduling-accept " + entry + ": program jar missing: "
          + programJar + "; FE/JSTG capture + build are integrator-owned (leased window)."
          + " Refusing, not skipping.");
    }
  }

  private static List<String> launcherArgv(
      String javaExe, List<String> classpath, String programJar, String entry) {
    List<String> argv = new ArrayList<>();
    argv.add(javaExe);
    argv.add(NATIVE_ACCESS_GRANT);
    argv.add("-Xverify:all");
    argv.add("-XX:-UsePerfData");
    argv.add("-Xmx1g");
    argv.add("-XX:ActiveProcessorCount=4");
    argv.add("-cp");
    argv.add(String.join(File.pathSeparator, classpath));
    argv.add("ghcjvm.rts.Main");
    argv.add("--io");
    argv.add(programJar);
    argv.add(entry);
    return argv;
  }

  private static final class Drain {
    byte[] bytes;
    Throwable failure;
  }

  private static Thread drainAsync(InputStream in, Drain drain) {
    Thread reader = new Thread(() -> {
      try (InputStream stream = in) {
        drain.bytes = stream.readAllBytes();
      } catch (Throwable failure) {
        drain.failure = failure;
      }
    }, "schedaccept-drain");
    reader.setDaemon(true);
    reader.start();
    return reader;
  }

  private static final class FeedOutcome {
    volatile boolean ready;
    volatile boolean fed;
    volatile boolean exitedEarly;
    volatile boolean eofWithoutReady;
    volatile Throwable failure;
    volatile byte[] stderrBytes;
  }

  /**
   * Ready-sync feeder: read the child's stderr until the ready
   * marker, sample child liveness (an already-exited child means the
   * wait never blocked: fail closed), then write the byte and close
   * stdin, then drain the rest of stderr until EOF. No fixed sleep:
   * the feed is causally after the marker and slow-start immune; the
   * run wall cap bounds a marker that never arrives (EOF or the kill
   * ends the read). Stdin is always released, so a stuck feed cannot
   * hold the child past the timeout.
   */
  private static Thread startFeeder(Process child, FeedOutcome outcome, FeedSpec feed) {
    Thread feeder = new Thread(() -> {
      ByteArrayOutputStream err = new ByteArrayOutputStream();
      try {
        InputStream stderr = child.getErrorStream();
        if (!readUntilMarker(stderr, err, feed.marker())) {
          outcome.eofWithoutReady = true;
          outcome.stderrBytes = err.toByteArray();
          return;
        }
        outcome.ready = true;
        if (!child.isAlive()) {
          outcome.exitedEarly = true;
          stderr.transferTo(err);
          outcome.stderrBytes = err.toByteArray();
          return;
        }
        child.getOutputStream().write(feed.value());
        child.getOutputStream().flush();
        outcome.fed = true;
        try {
          child.getOutputStream().close();
        } catch (IOException closeFailure) {
          if (outcome.failure == null) {
            outcome.failure = closeFailure;
          }
        }
        stderr.transferTo(err);
        outcome.stderrBytes = err.toByteArray();
      } catch (Throwable failure) {
        if (outcome.failure == null) {
          outcome.failure = failure;
        }
        try {
          child.getOutputStream().close();
        } catch (IOException ignored) {
          // Already failing; the close is best-effort.
        }
        if (outcome.stderrBytes == null) {
          outcome.stderrBytes = err.toByteArray();
        }
      }
    }, "schedaccept-stdin-feed");
    feeder.setDaemon(true);
    feeder.start();
    return feeder;
  }

  /**
   * Read until the marker is observed (true) or EOF (false),
   * accumulating every byte. The pinned marker has no self-overlap,
   * so a mismatch restarts the match (allowing a fresh start at the
   * current byte).
   */
  private static boolean readUntilMarker(InputStream in, ByteArrayOutputStream acc, byte[] marker)
      throws IOException {
    int matched = 0;
    for (;;) {
      int b = in.read();
      if (b < 0) {
        return false;
      }
      acc.write(b);
      if (b == (marker[matched] & 0xFF)) {
        if (++matched == marker.length) {
          return true;
        }
      } else {
        matched = (b == (marker[0] & 0xFF)) ? 1 : 0;
      }
    }
  }

  /**
   * Collect one launcher run: concurrent stream drains plus a wall
   * cap, so a stuck child kills and fails instead of wedging the
   * driver. On the feed path the feeder owns stderr (marker scan,
   * then rest-drain); its verdict is applied after the child
   * settles: feeder failure, a marker that never arrived, an early
   * exit, or an unaccounted feed all fail closed.
   */
  private static RunResult collect(Process child, String entry, long timeoutMs, Thread feeder,
      FeedOutcome feed, FeedSpec spec) throws InterruptedException {
    Drain stdout = new Drain();
    Drain stderr = new Drain();
    Thread outReader = drainAsync(child.getInputStream(), stdout);
    Thread errReader = feeder == null ? drainAsync(child.getErrorStream(), stderr) : null;
    boolean done = child.waitFor(timeoutMs, TimeUnit.MILLISECONDS);
    if (!done) {
      child.destroyForcibly();
      outReader.join(DRAIN_JOIN_MS);
      if (errReader != null) {
        errReader.join(DRAIN_JOIN_MS);
      }
      if (feeder != null) {
        feeder.join(DRAIN_JOIN_MS);
        throw new AssertionError("FAIL scheduling-accept " + entry + ": launcher exceeded "
            + timeoutMs + " ms; killed. Ready marker "
            + (feed.ready ? "observed" : "never arrived")
            + (feed.fed ? "; feed landed." : "; feed never landed.")
            + " Refusing, not passing.");
      }
      throw new AssertionError("FAIL scheduling-accept " + entry + ": launcher exceeded "
          + timeoutMs + " ms; killed. Refusing, not passing.");
    }
    outReader.join(DRAIN_JOIN_MS);
    if (errReader != null) {
      errReader.join(DRAIN_JOIN_MS);
    }
    if (stdout.bytes == null) {
      throw new AssertionError("FAIL scheduling-accept " + entry
          + ": stdout drain incomplete; refusing, not passing.");
    }
    if (stdout.failure != null) {
      throw new AssertionError("FAIL scheduling-accept " + entry + ": stdout drain failed: "
          + stdout.failure, stdout.failure);
    }
    byte[] errBytes;
    if (feeder != null) {
      feeder.join(DRAIN_JOIN_MS);
      if (feeder.isAlive()) {
        feeder.interrupt();
        throw new AssertionError("FAIL scheduling-accept " + entry
            + ": stdin feeder stuck past the drain window (internal); refusing, not passing.");
      }
      if (feed.failure != null) {
        throw new AssertionError("FAIL scheduling-accept " + entry + ": stdin feed failed: "
            + feed.failure, feed.failure);
      }
      if (feed.eofWithoutReady) {
        throw new AssertionError("FAIL scheduling-accept " + entry
            + ": child exited without the ready marker (the wait never armed; early exit"
            + " fails closed). exit=" + child.exitValue() + " stdout=" + escape(stdout.bytes));
      }
      if (!feed.ready) {
        throw new AssertionError("FAIL scheduling-accept " + entry
            + ": ready marker unaccounted (neither observed nor EOF; internal).");
      }
      if (feed.exitedEarly) {
        throw new AssertionError("FAIL scheduling-accept " + entry
            + ": child exited after the marker but before the stdin feed landed (the wait"
            + " must block; early exit fails closed). exit=" + child.exitValue() + " stdout="
            + escape(stdout.bytes));
      }
      if (!feed.fed) {
        throw new AssertionError("FAIL scheduling-accept " + entry
            + ": stdin feed unaccounted (marker observed, neither fed nor early-exit;"
            + " internal).");
      }
      if (feed.stderrBytes == null) {
        throw new AssertionError("FAIL scheduling-accept " + entry
            + ": stderr drain incomplete; refusing, not passing.");
      }
      errBytes = feed.stderrBytes;
    } else {
      if (stderr.bytes == null) {
        throw new AssertionError("FAIL scheduling-accept " + entry
            + ": stderr drain incomplete; refusing, not passing.");
      }
      if (stderr.failure != null) {
        throw new AssertionError("FAIL scheduling-accept " + entry + ": stderr drain failed: "
            + stderr.failure, stderr.failure);
      }
      errBytes = stderr.bytes;
    }
    String errText = new String(errBytes, StandardCharsets.UTF_8);
    if (errText.length() > 8000) {
      errText = errText.substring(errText.length() - 8000);
    }
    return new RunResult(child.exitValue(), stdout.bytes, errText);
  }

  /**
   * Run one --io probe through the real launcher and capture the outcome.
   *
   * @param javaExe java executable
   * @param classpath launcher classpath entries (RTS jar, then optional extras)
   * @param programJar built program jar; absent refuses loudly (owed capture)
   * @param entry --io entry (e.g. {@code Main.probeSched})
   * @param timeoutMs wall cap for the run; expiry kills and fails closed
   */
  public static RunResult runIoProgram(
      String javaExe, List<String> classpath, String programJar, String entry, long timeoutMs)
      throws IOException, InterruptedException {
    requireProgramJar(programJar, entry);
    ProcessBuilder pb =
        new ProcessBuilder(launcherArgv(javaExe, classpath, programJar, entry));
    // EOF-stdin oracle profile (FdWaitEntry convention): sched, timer,
    // stdin, handoff, and leftover probes run with stdin at EOF;
    // harmless for sched/timer/handoff/leftover, load-bearing for
    // stdin.
    pb.redirectInput(stdinEof());
    Process child = pb.start();
    return collect(child, entry, timeoutMs, null, null, null);
  }

  /**
   * Run one --io probe with a ready-synced stdin feed (the wakeup
   * leg) and capture the outcome. Stdin is a live-empty pipe at wait
   * time; the feed byte lands after the child's stderr ready marker
   * is observed (bounded synchronization, no fixed sleep).
   *
   * @param javaExe java executable
   * @param classpath launcher classpath entries (RTS jar, then optional extras)
   * @param programJar built program jar; absent refuses loudly (owed capture)
   * @param entry --io entry (e.g. {@code Main.probeStdinWakeup})
   * @param timeoutMs wall cap for the run; expiry kills and fails closed
   * @param feed the pinned stdin feed (ready marker plus value)
   */
  public static RunResult runIoProgramFeed(String javaExe, List<String> classpath,
      String programJar, String entry, long timeoutMs, FeedSpec feed)
      throws IOException, InterruptedException {
    requireProgramJar(programJar, entry);
    if (feed == null || feed.marker() == null || feed.marker().length == 0) {
      throw new IllegalArgumentException("feed needs a non-empty ready marker");
    }
    if (timeoutMs <= 0) {
      throw new IllegalArgumentException("timeout must be positive");
    }
    ProcessBuilder pb =
        new ProcessBuilder(launcherArgv(javaExe, classpath, programJar, entry));
    pb.redirectInput(ProcessBuilder.Redirect.PIPE);
    Process child = pb.start();
    FeedOutcome outcome = new FeedOutcome();
    Thread feeder = startFeeder(child, outcome, feed);
    return collect(child, entry, timeoutMs, feeder, outcome, feed);
  }

  // ---------- Deterministic timer-pump acceptance ----------
  //
  // VIRTUAL timers with exact scheduler stepping; no sleeps. Delays
  // reuse the DelayCheck MATRIX legs (us=20000 -> 20 ms, us=50000
  // -> 50 ms, us=60000000 -> 60000 ms). Each scenario throws
  // AssertionError naming its FAIL; the Check reports per-scenario
  // PASS/FAIL. Every scenario unbinds and shuts its scheduler down.

  private static void require(boolean ok, String fail) {
    if (!ok) {
      throw new AssertionError(fail);
    }
  }

  private static boolean hasTraceLine(List<String> trace, String prefix) {
    for (String line : trace) {
      if (line.startsWith(prefix)) {
        return true;
      }
    }
    return false;
  }

  /** Dequeue plus DONE under RtsLock: the completed-root simulation. */
  private static void completeRoot(Scheduler s, Fiber root) {
    s.block(root);
    synchronized (RtsLock.LOCK) {
      root.blockedOn = null;
      root.waitToken = null;
      root.state = FiberState.DONE;
    }
  }

  private static void release(Scheduler s) {
    try {
      s.unbindCarrier(0);
    } catch (RuntimeException ignored) {
      // Never bound.
    }
    s.shutdown();
  }

  /**
   * M1: a parent that goes run-queue-idle with a pending child timer
   * wakes and observes the timer-gated handoff (value 7), through
   * exact stepping: idle, never-early, fire, settle-before-apply,
   * child resume, put-before-apply, parent resume-and-observe,
   * quiesce. Not hang (bounded steps throughout), not busy-spin
   * (each idle step is one call returning false).
   */
  public static void pumpMechanismHandoff() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      MVar m = new MVar(s.trace);
      Fiber parent = s.newFiber(0);
      parent.next = ContinueResume.frame();
      int takeSt = m.take(parent);
      require(takeSt == Abi.BLOCK,
          "FAIL pump-mechanism-handoff: take on empty must BLOCK, st=" + takeSt);
      require(parent.state == FiberState.BLOCKED && parent.blockedOn == m,
          "FAIL pump-mechanism-handoff: parent must park on the MVar, state=" + parent.state);
      Fiber child = s.newFiber(0);
      child.next = ContinueResume.frame();
      int delaySt = Delay.delayUs(child, 20_000L);
      require(delaySt == Abi.BLOCK,
          "FAIL pump-mechanism-handoff: delay must BLOCK, st=" + delaySt);
      require(child.state == FiberState.BLOCKED
              && child.blockedOn instanceof TimerService.Handle,
          "FAIL pump-mechanism-handoff: child must park on a timer handle, blockedOn="
              + child.blockedOn);
      require(s.caps.get(0).runq.isEmpty(),
          "FAIL pump-mechanism-handoff: run queue must be idle, runq=" + s.caps.get(0).runq);
      require(!s.stepCapability(0),
          "FAIL pump-mechanism-handoff: pre-fire step must dispatch nothing, trace=" + s.trace);
      ts.advanceVirtual(19L);
      require(!hasTraceLine(s.trace, "timer-fire"),
          "FAIL pump-mechanism-handoff: must not fire before the deadline, trace=" + s.trace);
      ts.advanceVirtual(1L);
      require(hasTraceLine(s.trace, "timer-fire"),
          "FAIL pump-mechanism-handoff: must fire at the deadline, trace=" + s.trace);
      require(child.state == FiberState.BLOCKED && child.blockedOn != null,
          "FAIL pump-mechanism-handoff: fire settles but the owner has not applied yet;"
              + " child must still be BLOCKED, state=" + child.state);
      require(s.stepCapability(0),
          "FAIL pump-mechanism-handoff: post-fire step must dispatch the child");
      require(hasTraceLine(s.trace, "wakeup "),
          "FAIL pump-mechanism-handoff: timer wake must be applied, trace=" + s.trace);
      require(child.state == FiberState.DONE && child.blockedOn == null
              && child.waitToken == null,
          "FAIL pump-mechanism-handoff: child must resume to DONE, state=" + child.state);
      child.r[1] = Integer.valueOf(7);
      int putSt = m.put(child);
      require(putSt == Abi.CONTINUE,
          "FAIL pump-mechanism-handoff: put into empty must CONTINUE, st=" + putSt);
      require(child.state == FiberState.DONE,
          "FAIL pump-mechanism-handoff: put must not revive the DONE child");
      require(parent.state == FiberState.BLOCKED && parent.blockedOn != null,
          "FAIL pump-mechanism-handoff: put posts but the owner has not applied yet;"
              + " parent must still be BLOCKED, state=" + parent.state);
      require(s.stepCapability(0),
          "FAIL pump-mechanism-handoff: post-put step must dispatch the parent");
      require(hasTraceLine(s.trace, "handoff "),
          "FAIL pump-mechanism-handoff: MVar handoff must be applied, trace=" + s.trace);
      require(parent.state == FiberState.DONE,
          "FAIL pump-mechanism-handoff: parent must resume to DONE, state=" + parent.state);
      require(Integer.valueOf(7).equals(parent.r[0]),
          "FAIL pump-mechanism-handoff: parent must observe 7, r0=" + parent.r[0]);
      for (int i = 0; i < 20; i++) {
        require(!s.stepCapability(0),
            "FAIL pump-mechanism-handoff: quiescent step " + i + " dispatched, trace=" + s.trace);
      }
    } finally {
      release(s);
    }
  }

  /**
   * M2: a DONE root with a leftover far-future child timer (the 60 s
   * MATRIX leg, mirroring {@code probeTimerLeftover}) stays
   * quiescent at the scheduler level and shuts down cleanly: idle
   * steps dispatch nothing and shutdown detaches without hanging.
   */
  public static void pumpMechanismDoneQuiesce() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber root = s.newFiber(0);
      Fiber child = s.newFiber(0);
      child.next = ContinueResume.frame();
      int delaySt = Delay.delayUs(child, 60_000_000L);
      require(delaySt == Abi.BLOCK,
          "FAIL pump-mechanism-done-quiesce: delay must BLOCK, st=" + delaySt);
      completeRoot(s, root);
      require(s.caps.get(0).runq.isEmpty(),
          "FAIL pump-mechanism-done-quiesce: run queue must be idle");
      for (int i = 0; i < 20; i++) {
        require(!s.stepCapability(0),
            "FAIL pump-mechanism-done-quiesce: idle step " + i + " dispatched");
      }
      s.shutdown();
      require(hasTraceLine(s.trace, "shutdown"),
          "FAIL pump-mechanism-done-quiesce: shutdown must be recorded, trace=" + s.trace);
      require(s.caps.get(0).runq.isEmpty(),
          "FAIL pump-mechanism-done-quiesce: run queue must drain at shutdown");
    } finally {
      release(s);
    }
  }

  /**
   * M3: a cancelled timer never fires and its waiter still resumes:
   * cancel settles without clearing the park (settle-before-apply is
   * observable pre-drain), advancing past the deadline fires
   * nothing, and stepping resumes the fiber to DONE.
   */
  public static void pumpMechanismCancelRelease() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int delaySt = Delay.delayUs(f, 50_000L);
      require(delaySt == Abi.BLOCK,
          "FAIL pump-mechanism-cancel: delay must BLOCK, st=" + delaySt);
      require(f.blockedOn instanceof TimerService.Handle,
          "FAIL pump-mechanism-cancel: must park on a timer handle");
      TimerService.Handle h = (TimerService.Handle) f.blockedOn;
      require(ts.cancel(h), "FAIL pump-mechanism-cancel: cancel must succeed");
      require(f.state == FiberState.BLOCKED && f.blockedOn != null,
          "FAIL pump-mechanism-cancel: cancel settles but the owner has not applied yet;"
              + " fiber must still be BLOCKED, state=" + f.state);
      ts.advanceVirtual(100L);
      require(!hasTraceLine(s.trace, "timer-fire"),
          "FAIL pump-mechanism-cancel: cancelled timer must never fire, trace=" + s.trace);
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      require(f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null,
          "FAIL pump-mechanism-cancel: cancel-wake must resume to DONE, state=" + f.state);
      require(!s.stepCapability(0),
          "FAIL pump-mechanism-cancel: quiescent step must dispatch nothing");
    } finally {
      release(s);
    }
  }

  /**
   * C1: the production {@code Main.waitForeignRoot} beat holds a
   * run-queue-idle BLOCKED root while an owned child timer is
   * pending, and the beat loop completes the handoff: beat (hold),
   * deterministic 5 ms time slice, steps, until the child resumes;
   * then the put and the parent's observation of 7; then the beat
   * releases on the DONE root. Bounded beats throughout: not hang
   * (completion inside the cap), not busy-spin (every beat is one
   * park-and-drain returning a boolean).
   *
   * <p>Failing-first against the pre-pump tree: without the R5
   * owned-handle scan the first beat releases (false) and this
   * scenario fails naming the owed repair (owner: integrator).
   */
  public static void pumpContractHold() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      MVar m = new MVar(s.trace);
      Fiber parent = s.newFiber(0);
      parent.next = ContinueResume.frame();
      require(m.take(parent) == Abi.BLOCK,
          "FAIL pump-contract-hold: take on empty must BLOCK");
      Fiber child = s.newFiber(0);
      child.next = ContinueResume.frame();
      require(Delay.delayUs(child, 20_000L) == Abi.BLOCK,
          "FAIL pump-contract-hold: delay must BLOCK");
      require(s.caps.get(0).runq.isEmpty(),
          "FAIL pump-contract-hold: run queue must be idle");
      int beats = 0;
      while (child.state != FiberState.DONE && beats < 20) {
        require(Main.waitForeignRoot(s, parent),
            "FAIL pump-contract-hold: beat " + beats + " released with a pending owned timer"
                + " (needs the R5 waitForeignRoot owned-handle scan; owner: integrator).");
        beats++;
        ts.advanceVirtual(5L);
        int guard = 10;
        while (child.state != FiberState.DONE && guard-- > 0 && s.stepCapability(0)) {
          // Drain dispatches until the child resumes or the queue idles.
        }
      }
      require(child.state == FiberState.DONE,
          "FAIL pump-contract-hold: child must resume through the beat loop, beats=" + beats
              + " state=" + child.state);
      child.r[1] = Integer.valueOf(7);
      require(m.put(child) == Abi.CONTINUE,
          "FAIL pump-contract-hold: put into empty must CONTINUE");
      int guard = 10;
      while (parent.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      require(parent.state == FiberState.DONE
              && Integer.valueOf(7).equals(parent.r[0]),
          "FAIL pump-contract-hold: parent must observe 7, state=" + parent.state + " r0="
              + parent.r[0]);
      require(!Main.waitForeignRoot(s, parent),
          "FAIL pump-contract-hold: beat must release once the root is DONE");
    } finally {
      release(s);
    }
  }

  /**
   * C2: the production beat never waits for a DONE root, even with a
   * leftover pending child timer (the 60 s leg): it releases
   * immediately, so shutdown (which detaches the children) is
   * reached instead of hanging past completion. Guards the repair
   * against over-waiting; passes pre- and post-pump.
   */
  public static void pumpContractDoneRelease() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber root = s.newFiber(0);
      Fiber child = s.newFiber(0);
      child.next = ContinueResume.frame();
      require(Delay.delayUs(child, 60_000_000L) == Abi.BLOCK,
          "FAIL pump-contract-done-release: delay must BLOCK");
      completeRoot(s, root);
      require(s.caps.get(0).runq.isEmpty(),
          "FAIL pump-contract-done-release: run queue must be idle");
      require(!Main.waitForeignRoot(s, root),
          "FAIL pump-contract-done-release: beat must release on a DONE root with a leftover"
              + " timer (over-wait hangs past completion).");
    } finally {
      release(s);
    }
  }

  /**
   * C3a: the production beat releases when the only owned timer was
   * cancelled and its wake applied (child DONE, parent still
   * MVar-blocked with no put coming): a cancelled timer is not
   * pending, so the wait ends and the MVar deadlock faults at
   * mapping instead of hanging. Guards the repair against
   * over-waiting on cancelled handles.
   */
  public static void pumpContractCancelApplied() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      MVar m = new MVar(s.trace);
      Fiber parent = s.newFiber(0);
      parent.next = ContinueResume.frame();
      require(m.take(parent) == Abi.BLOCK,
          "FAIL pump-contract-cancel-applied: take on empty must BLOCK");
      Fiber child = s.newFiber(0);
      child.next = ContinueResume.frame();
      require(Delay.delayUs(child, 20_000L) == Abi.BLOCK,
          "FAIL pump-contract-cancel-applied: delay must BLOCK");
      require(child.blockedOn instanceof TimerService.Handle,
          "FAIL pump-contract-cancel-applied: must park on a timer handle");
      require(ts.cancel((TimerService.Handle) child.blockedOn),
          "FAIL pump-contract-cancel-applied: cancel must succeed");
      int guard = 10;
      while (child.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      require(child.state == FiberState.DONE,
          "FAIL pump-contract-cancel-applied: cancel-wake must resume to DONE");
      require(parent.state == FiberState.BLOCKED && s.caps.get(0).runq.isEmpty(),
          "FAIL pump-contract-cancel-applied: parent must stay MVar-blocked on an idle queue");
      require(!Main.waitForeignRoot(s, parent),
          "FAIL pump-contract-cancel-applied: beat must release when the only owned timer"
              + " was cancelled (over-wait hangs to the dead deadline).");
    } finally {
      release(s);
    }
  }

  // ---------- Cancel-drive regression (Goal 0028) ----------
  //
  // Full-rootdrive probes through the REAL Main caller path (not the
  // wait helper alone): the root is BLOCKED on an MVar, the timer child
  // is cancelled between the final idle step and the wait beat, and the
  // child continuation puts the root MVar. Both gated windows after the
  // last idle drain are covered: (a) the cancel wake already posted but
  // unapplied, (b) the cancel settled with the wake withheld (the
  // producer's settle-before-post gap). Each probe enters the real
  // Main.awaitForeignRoot loop at the documented pre-state, then takes
  // the real snapshot/mapping verdict for the root: exit 0 with the
  // value observed, never the premature idle-nonterminal fault.

  /**
   * Test double for compiled child code in the cancel-drive probes: on
   * resume after the timer wait, put 7 into the MVar, then RETURN to
   * the caller's frame (typically Stop). Installed into {@code
   * child.next} before the delay parks; an RC-2 {@link ResumePoint}
   * like {@link ContinueResume}, so production park checks accept it.
   */
  static final class PutResume extends Code implements ResumePoint {
    private final MVar mVar;
    private final Info frame;

    PutResume(MVar mVar) {
      this.mVar = mVar;
      this.frame = Info.block(this, 0, Abi.RETURN_POINT, "<put-resume>", 0, 1, 0, 0);
    }

    @Override
    public Info info() {
      return frame;
    }

    @Override
    public Info info(int label) {
      return frame;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[1] = Integer.valueOf(7);
      if (mVar.put(f) == Abi.BLOCK) {
        return Abi.BLOCK;
      }
      return Abi.RETURN;
    }
  }

  /** Shared cancel-drive stimulus: timers, MVar, MVar-blocked root, timer child. */
  private record CancelDriveSetup(TimerService timers, MVar mVar, Fiber parent, Fiber child) {}

  /**
   * Build the cancel-drive pre-state on {@code s}: the root takes from
   * an empty MVar (BLOCKED), the child delays with the put continuation
   * (BLOCKED on a timer handle), and the final idle step dispatches
   * nothing (the {@code more == false} handoff into the real wait-beat
   * loop). The caller injects its window's cancel next.
   */
  private static CancelDriveSetup cancelDriveSetup(String tag, Scheduler s) {
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    MVar m = new MVar(s.trace);
    Fiber parent = s.newRoot(0, 1000L, 64, false, ContinueResume.frame(), false);
    parent.next = ContinueResume.frame();
    // W14-4: MVar.take runs on the caller (the resume-install writes the
    // caller's own lanes), so mount the fresh root by hand before parking
    // it whitebox-style; the park detaches again (cf. Wave14CapabilityScratchCheck).
    parent.mount(s.caps.get(0));
    require(m.take(parent) == Abi.BLOCK,
        "FAIL " + tag + ": take on empty must BLOCK");
    Fiber child = s.newFiber(0);
    child.next = new PutResume(m).info();
    require(Delay.delayUs(child, 20_000L) == Abi.BLOCK,
        "FAIL " + tag + ": delay must BLOCK");
    require(child.blockedOn instanceof TimerService.Handle,
        "FAIL " + tag + ": child must park on a timer handle");
    require(s.caps.get(0).runq.isEmpty(),
        "FAIL " + tag + ": run queue must be idle");
    require(!s.stepCapability(0),
        "FAIL " + tag + ": final idle step must dispatch nothing");
    return new CancelDriveSetup(ts, m, parent, child);
  }

  /**
   * Real runIo verdict for the driven root: snapshot plus mapping, as
   * the owned path reports it. Exit 0 with the parent DONE on 7 and
   * the child DONE; both dispatches charged to the step cap with the
   * terminal flag false; the beat released on the DONE root.
   */
  private static void cancelDriveVerdict(
      String tag, Scheduler s, Fiber parent, Fiber child, Main.DriveState d) {
    Main.IoOutcome o = new Main.IoOutcome();
    Main.takeSnapshot(s, parent, o);
    o.saved = true;
    o.owned = Main.ownedBySelf(s);
    int exit = Main.mapIoOutcome("canceldrive-" + tag + ".jar", parent, o, false);
    require(exit == Abi.EXIT_OK,
        "FAIL " + tag + ": root must complete via the MVar put, exit=" + exit
            + " state=" + parent.state + " r0=" + parent.readHandoffRef(0));
    require(parent.state == FiberState.DONE && Integer.valueOf(7).equals(parent.readHandoffRef(0)),
        "FAIL " + tag + ": parent must observe 7, state=" + parent.state + " r0=" + parent.readHandoffRef(0));
    require(child.state == FiberState.DONE,
        "FAIL " + tag + ": child must resume to DONE, state=" + child.state);
    require(d.steps == 2,
        "FAIL " + tag + ": each dispatch must charge the step cap, steps=" + d.steps);
    require(!d.more,
        "FAIL " + tag + ": terminal step flag must be false at release");
    require(!Main.waitForeignRoot(s, parent),
        "FAIL " + tag + ": beat must release once the root is DONE");
  }

  /**
   * Cancel-drive window (a): the timer child is cancelled between the
   * final idle step and the wait beat, so its wake is posted-but-
   * unapplied when the real wait-beat loop runs. The loop must drain
   * and re-step before releasing: the child resumes, puts 7, and the
   * root completes. Failing-first: on the seed the beat releases and
   * the caller snapshots the BLOCKED root (EXIT_FAULT, {@code root
   * idle nonterminal}) before the pending wake runs.
   */
  public static void cancelDrivePostedWake() {
    String tag = "canceldrive-posted";
    Scheduler s = new Scheduler(1);
    try {
      CancelDriveSetup st = cancelDriveSetup(tag, s);
      require(st.timers().cancel((TimerService.Handle) st.child().blockedOn),
          "FAIL " + tag + ": cancel must succeed");
      require(st.child().state == FiberState.BLOCKED && st.child().blockedOn != null,
          "FAIL " + tag + ": child must still be BLOCKED pre-drain");
      Main.DriveState d = new Main.DriveState();
      Main.awaitForeignRoot(s, st.parent(), d);
      cancelDriveVerdict(tag, s, st.parent(), st.child(), d);
    } finally {
      release(s);
    }
  }

  /**
   * Cancel-drive window (b): the timer child is settled between the
   * final idle step and the wait beat with its wake withheld (the
   * producer's settle-before-post gap, held deterministically): the
   * cancelled handle is visible but no wake sits in the owner inbox.
   * The beat at that instant must HOLD (settled without a posted wake
   * is still pending); after the late post lands, the real wait-beat
   * loop drives the put and the root completes. Failing-first: on the
   * seed the first beat releases on the bare cancelled flag.
   */
  public static void cancelDriveWithheldWake() {
    String tag = "canceldrive-withheld";
    Scheduler s = new Scheduler(1);
    try {
      CancelDriveSetup st = cancelDriveSetup(tag, s);
      TimerService.Handle h = (TimerService.Handle) st.child().blockedOn;
      require(h.cancelSelf(),
          "FAIL " + tag + ": cancelSelf must settle");
      require(st.child().state == FiberState.BLOCKED && st.child().blockedOn != null,
          "FAIL " + tag + ": child must still be BLOCKED pre-drain");
      require(Main.waitForeignRoot(s, st.parent()),
          "FAIL " + tag + ": beat must hold while a cancelled timer's wake is withheld"
              + " (settled without a posted wake is still pending).");
      // The producer's postWake lands late: exact replica of
      // TimerService.postWake (same target/token, same owner inbox).
      s.postToOwner(st.child(), new MessageWakeup(st.child(), h.edge));
      Main.DriveState d = new Main.DriveState();
      Main.awaitForeignRoot(s, st.parent(), d);
      cancelDriveVerdict(tag, s, st.parent(), st.child(), d);
    } finally {
      release(s);
    }
  }

  /**
   * C3b (strict): the production beat releases on a cancelled timer
   * even before its wake is applied (child still BLOCKED, wake
   * already posted to the owner inbox): cancellation settles, so
   * nothing foreign is outstanding and the step loop (not the wait)
   * owns the pending inbox drain. Guards the repair's scan against
   * counting cancelled handles as pending.
   */
  public static void pumpContractCancelPending() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      MVar m = new MVar(s.trace);
      Fiber parent = s.newFiber(0);
      parent.next = ContinueResume.frame();
      require(m.take(parent) == Abi.BLOCK,
          "FAIL pump-contract-cancel-pending: take on empty must BLOCK");
      Fiber child = s.newFiber(0);
      child.next = ContinueResume.frame();
      require(Delay.delayUs(child, 20_000L) == Abi.BLOCK,
          "FAIL pump-contract-cancel-pending: delay must BLOCK");
      require(child.blockedOn instanceof TimerService.Handle,
          "FAIL pump-contract-cancel-pending: must park on a timer handle");
      require(ts.cancel((TimerService.Handle) child.blockedOn),
          "FAIL pump-contract-cancel-pending: cancel must succeed");
      require(child.state == FiberState.BLOCKED && child.blockedOn != null,
          "FAIL pump-contract-cancel-pending: child must still be BLOCKED pre-drain");
      require(!Main.waitForeignRoot(s, parent),
          "FAIL pump-contract-cancel-pending: beat must release on a cancelled timer even"
              + " before its wake is applied (cancelled is settled, not pending).");
    } finally {
      release(s);
    }
  }

  /**
   * Exit-overtake at the false-wait/cancel-release boundary: the cancel
   * window is the posted-wake one (the release guard WOULD drain and
   * re-step: child resumes, puts 7, root completes), but an exit request
   * publishes before the wait-beat loop runs with no request visible at
   * entry. The wait must end with NO side-effect dispatch: no steps, no
   * state change, the child still parked on its timer handle. The caller
   * re-reads {@code s.exitRequest} and terminates. Failing-first: without
   * the identity gate the guard drains and dispatches both fibers.
   */
  public static void exitOvertakeAtReleaseBoundary() {
    String tag = "exitovertake-boundary";
    Scheduler s = new Scheduler(1);
    try {
      CancelDriveSetup st = cancelDriveSetup(tag, s);
      require(st.timers().cancel((TimerService.Handle) st.child().blockedOn),
          "FAIL " + tag + ": cancel must succeed");
      require(!Main.waitForeignRoot(s, st.parent()),
          "FAIL " + tag + ": pre-state must sit at the release boundary (beat false)");
      s.exitRequest =
          new RuntimeExitControl.Request(7, false, RuntimeExitControl.Kind.EXIT);
      Main.DriveState d = new Main.DriveState();
      Main.awaitForeignRoot(s, st.parent(), d, null);
      require(d.steps == 0,
          "FAIL " + tag + ": no dispatch after overtake, steps=" + d.steps);
      require(!d.more,
          "FAIL " + tag + ": terminal step flag must stay false");
      require(st.child().state == FiberState.BLOCKED && st.child().blockedOn != null,
          "FAIL " + tag + ": child must stay parked, state=" + st.child().state);
      require(st.parent().state == FiberState.BLOCKED,
          "FAIL " + tag + ": parent must stay BLOCKED, state=" + st.parent().state);
      require(s.exitRequest.value() == 7
          && s.exitRequest.kind() == RuntimeExitControl.Kind.EXIT,
          "FAIL " + tag + ": request must survive for the caller verdict");
    } finally {
      release(s);
    }
  }

  /**
   * Signal-terminal outer-boundary routing (kill-free legs only): a
   * null or non-SIGNAL cell faults loudly, and a SIGNAL cell in the
   * pure profile faults loudly on the refused delivery route (the
   * profile gate throws before any setup is touched). Every leg
   * consumes the cell. Real delivery dies by the signal and is
   * covered by the owned-child legs of {@code SignalTerminalCheck},
   * never here: this probe refuses to run native-selected.
   */
  public static void exitSignalTerminalRouting() {
    String tag = "exitsignal-routing";
    require(!SignalTerminal.isNativeProfile(),
        "FAIL " + tag + ": probe needs the pure profile (never kill the harness)");
    Main.signalTerminalRequest = null;
    require(Main.deliverSignalTerminal() == Abi.EXIT_FAULT,
        "FAIL " + tag + ": null cell must fault");
    require(Main.signalTerminalRequest == null,
        "FAIL " + tag + ": null leg must leave the cell clear");
    Main.signalTerminalRequest =
        new RuntimeExitControl.Request(0, false, RuntimeExitControl.Kind.EXIT);
    require(Main.deliverSignalTerminal() == Abi.EXIT_FAULT,
        "FAIL " + tag + ": non-SIGNAL cell must fault");
    require(Main.signalTerminalRequest == null,
        "FAIL " + tag + ": wrong-kind leg must consume the cell");
    Main.signalTerminalRequest =
        new RuntimeExitControl.Request(15, false, RuntimeExitControl.Kind.SIGNAL);
    require(Main.deliverSignalTerminal() == Abi.EXIT_FAULT,
        "FAIL " + tag + ": pure-profile SIGNAL must fault on the refused route");
    require(Main.signalTerminalRequest == null,
        "FAIL " + tag + ": refused leg must consume the cell");
  }

  /**
   * Exit-overtake abandons the safe-exit C-finalizer drain: one real C
   * finalizer is planted (test-known function address, never executed
   * here), the drain runs under a stale request while a newer one is
   * published, and the planted entry must survive untouched with the
   * overtake diagnostic recorded. No native finalizer runs on this path.
   */
  public static void exitOvertakeAbandonsCFinalizerDrain() {
    String tag = "exitovertake-drain";
    Scheduler s = new Scheduler(1);
    try {
      Weak.resetForTest();
      Fiber f = s.newFiber(0);
      Info boxInfo = Info.constructor("ExitOvertake.Box", 1, new byte[] {Abi.REP_REF});
      require(Weak.mkNoFinalizer(f, new Con.R1(boxInfo, "ck"), new Con.R1(boxInfo, "cv"))
              == Abi.RETURN,
          "FAIL " + tag + ": mkNoFinalizer must RETURN");
      Weak w = (Weak) f.r[0];
      Addr release = LibdwDisabled.poolReleaseAddress();
      require(Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w) == Abi.RETURN,
          "FAIL " + tag + ": addC must RETURN");
      require(Weak.peekCFinalizers(w).size() == 1,
          "FAIL " + tag + ": one finalizer must be planted");
      RuntimeExitControl.Request stale =
          new RuntimeExitControl.Request(0, false, RuntimeExitControl.Kind.EXIT);
      RuntimeExitControl.Request newer =
          new RuntimeExitControl.Request(7, false, RuntimeExitControl.Kind.EXIT);
      s.exitRequest = newer;
      Main.IoOutcome o = new Main.IoOutcome();
      Main.drainCFinalizersOnce(s, o, stale);
      require(Weak.peekCFinalizers(w).size() == 1,
          "FAIL " + tag + ": overtake must leave the planted entry untouched");
      require(s.exitRequest == newer,
          "FAIL " + tag + ": drain must not disturb the published request");
      require(o.cleanupDiags.size() == 1
          && o.cleanupDiags.get(0).contains("overtake"),
          "FAIL " + tag + ": overtake diagnostic must be recorded, diags=" + o.cleanupDiags);
    } finally {
      Weak.resetForTest();
      release(s);
    }
  }
}
