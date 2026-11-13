// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * In-process checks for {@link StrerrorOps}, the FFI-A {@code
 * base_strerror_r} leg.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.StrerrorCheck}. Exits nonzero on any failure.
 * The gate leg spawns one denied child without the native-access flag;
 * pass {@code --no-denied-spawn} to omit that spawn in deny-fork
 * sandboxes (the denied criteria are identical).
 *
 * <p>Refusal rows assert the exact contract: no native call (bytes
 * preserved), errno untouched, and a {@code REFUSED} discriminant.
 * Native rows pin the libc XSI call plus the exact shim ellipsis rule
 * against sentinel-filled spans, so a C write is proved rather than
 * assumed. Message text itself is libc's and pinned only for shape
 * (NUL-terminated, printable); the ellipsis bytes and positions are
 * the shim rule and pinned exactly.
 */
public final class StrerrorCheck {
  private StrerrorCheck() {}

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
      return msg != null && msg.startsWith("REFUSED") ? msg : "WRONG REFUSAL: " + msg;
    } catch (Throwable t) {
      return "WRONG THROWABLE: " + t;
    }
    return null;
  }

  private static boolean isRefused(String msg, String discriminant) {
    return msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant);
  }

  private static byte[] readBytes(NativeSegment seg, long at, int len) {
    byte[] out = new byte[len];
    for (int i = 0; i < len; i++) {
      out[i] = seg.getByte(at + i);
    }
    return out;
  }

  private static void fillSentinel(NativeSegment seg, long at, int len) {
    for (int i = 0; i < len; i++) {
      seg.setByte(at + i, (byte) 0xA5);
    }
  }

  public static void main(String[] args) {
    if (args.length > 0 && "--probe-native-access".equals(args[0])) {
      probeNativeAccessChild();
      return;
    }
    boolean allowSpawn = !(args.length > 0 && "--no-denied-spawn".equals(args[0]));
    if (args.length > 0 && allowSpawn) {
      System.err.println("usage: StrerrorCheck [--no-denied-spawn]");
      System.exit(2);
      return;
    }
    nativeAccessGate(allowSpawn);
    pureRefusals();
    nativeRows();
    requestRefusals();
    laneMechanics();
    snapshotInflight();
    shutdownUnlink();
    fiberRoundtrip();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("strerror-cases " + passed);
  }

  private static void probeNativeAccessChild() {
    try {
      StrerrorOps.requireNativeAccess();
    } catch (IllegalStateException e) {
      System.out.println("ACCESS-DENIED: " + e.getMessage());
      System.exit(2);
      return;
    }
    System.out.println("ACCESS-GRANTED");
  }

  private static void nativeAccessGate(boolean allowSpawn) {
    boolean granted = false;
    String grantDetail = "";
    try {
      StrerrorOps.requireNativeAccess();
      granted = true;
    } catch (IllegalStateException e) {
      grantDetail = String.valueOf(e.getMessage());
    }
    check("gate.inprocess-granted", granted,
        "gate refused despite --enable-native-access: " + grantDetail);
    if (!allowSpawn) {
      return;
    }
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String classpath = System.getProperty("java.class.path");
    List<String> cmd = List.of(javaBin, "-Xmx1g", "-Xverify:all", "-cp", classpath,
        "ghcjvm.rts.StrerrorCheck", "--probe-native-access");
    int exit = -1;
    String out = "";
    String spawnDetail = "";
    try {
      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.redirectErrorStream(true);
      Process child = pb.start();
      if (!child.waitFor(60, TimeUnit.SECONDS)) {
        child.destroyForcibly();
        spawnDetail = "child timed out after 60s";
      } else {
        exit = child.exitValue();
        out = new String(child.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
      }
    } catch (Exception e) {
      spawnDetail = String.valueOf(e);
    }
    check("gate.child-denied", exit == 2 && out.contains("REFUSED"),
        "exit=" + exit + " out=" + out.trim() + " " + spawnDetail);
  }

  private static void pureRefusals() {
    // Null, non-native, closed: no segment touched, no native activity.
    String mNull = refusedMessage(() -> StrerrorOps.strerror(2, null, 512));
    check("refuse.null", isRefused(mNull, "null Addr"), String.valueOf(mNull));
    Addr pure = Addr.pure(0);
    String mPure = refusedMessage(() -> StrerrorOps.strerror(2, pure, 512));
    check("refuse.non-native", isRefused(mPure, "not a NATIVE"), String.valueOf(mPure));
    NativeSegment closed = new NativeSegment(512);
    closed.close();
    String mClosedFactory =
        refusedMessage(() -> StrerrorOps.strerror(2, Addr.nativeAddr(closed, 0), 512));
    check("refuse.closed-factory", isRefused(mClosedFactory, "closed"),
        String.valueOf(mClosedFactory));
    NativeSegment doomed = new NativeSegment(512);
    Addr doomedAddr = Addr.nativeAddr(doomed, 0);
    doomed.close();
    String mClosedUse =
        refusedMessage(() -> StrerrorOps.strerror(2, doomedAddr, 512));
    check("refuse.closed-use-after-close", isRefused(mClosedUse, "closed or missing"),
        String.valueOf(mClosedUse));

    // Span overflow and sub-4 buflen refuse with bytes preserved.
    NativeSegment seg = new NativeSegment(32);
    try {
      Addr over = Addr.nativeAddr(seg, 30);
      byte[] before = readBytes(seg, 0, 32);
      DeviceErrno.set(DeviceErrno.EBADF);
      String mOver = refusedMessage(() -> StrerrorOps.strerror(2, over, 8));
      check("refuse.span-overflow", isRefused(mOver, "span"), String.valueOf(mOver));
      check("refuse.span-bytes",
          java.util.Arrays.equals(before, readBytes(seg, 0, 32)), "target moved");
      check("refuse.span-errno", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      String mTiny = refusedMessage(
          () -> StrerrorOps.strerror(2, Addr.nativeAddr(seg, 0), 3));
      check("refuse.buflen-3", isRefused(mTiny, "span"), String.valueOf(mTiny));
      check("refuse.buflen-3-bytes",
          java.util.Arrays.equals(before, readBytes(seg, 0, 32)), "target moved");
    } finally {
      seg.close();
    }

    // Read-only target refuses with no call, bytes preserved.
    NativeSegment target = NativeSegment.readOnlyCString(new byte[64]);
    byte[] roBefore = readBytes(target, 0, 64);
    DeviceErrno.set(DeviceErrno.EBADF);
    String mRo = refusedMessage(
        () -> StrerrorOps.strerror(2, Addr.nativeAddr(target, 0), 64));
    check("refuse.readonly", isRefused(mRo, "read-only"), String.valueOf(mRo));
    check("refuse.readonly-errno", DeviceErrno.get() == DeviceErrno.EBADF,
        "errno=" + DeviceErrno.get());
    check("refuse.readonly-bytes",
        java.util.Arrays.equals(roBefore, readBytes(target, 0, 64)), "target moved");

    // Lifted-intersecting span refuses: [4,20) meets the cell [8,16).
    NativeSegment lift = new NativeSegment(32);
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr("strerror-lifted");
    try {
      StablePtrCells.installStablePtrCells(lift, Map.of(8L, (Object) carrier));
      byte[] liftBefore = readBytes(lift, 0, 32);
      DeviceErrno.set(DeviceErrno.EBADF);
      String mLift = refusedMessage(
          () -> StrerrorOps.strerror(2, Addr.nativeAddr(lift, 4), 16));
      check("refuse.lifted", isRefused(mLift, "lifted"), String.valueOf(mLift));
      check("refuse.lifted-errno", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      check("refuse.lifted-bytes",
          java.util.Arrays.equals(liftBefore, readBytes(lift, 0, 32)), "target moved");
    } finally {
      StableTable.RUNTIME.free(carrier.id);
      lift.close();
    }
  }

  private static void nativeRows() {
    // Normal call first: binding is lazy, so this publishes the pair
    // the bind pins below report. Sentinel fill proves C wrote the
    // terminator; rc 0 with a NUL-terminated printable message.
    NativeSegment msg = new NativeSegment(512);
    try {
      fillSentinel(msg, 0, 512);
      DeviceErrno.set(DeviceErrno.EBADF);
      int rc;
      try {
        rc = StrerrorOps.strerror(2, Addr.nativeAddr(msg, 0), 512);
      } catch (IllegalStateException e) {
        check("native.bind", false, String.valueOf(e.getMessage()));
        return;
      }
      String lib = StrerrorOps.boundLibrary();
      String sym = StrerrorOps.boundSymbol();
      check("native.bind", true, "");
      System.out.println("strerror bound: " + lib + " :: " + sym);
      check("native.symbol-known",
          "__xpg_strerror_r".equals(sym) || "strerror_r".equals(sym), "sym=" + sym);
      byte[] bytes = readBytes(msg, 0, 512);
      int nul = -1;
      for (int i = 0; i < bytes.length; i++) {
        if (bytes[i] == 0) {
          nul = i;
          break;
        }
      }
      boolean printable = nul > 0;
      for (int i = 0; printable && i < nul; i++) {
        byte b = bytes[i];
        printable = b >= 0x20 && b < 0x7F;
      }
      check("native.normal-rc", rc == 0, "rc=" + rc);
      check("native.normal-nul", nul > 0, "nul=" + nul);
      check("native.normal-printable", printable,
          "head=" + new String(bytes, 0, Math.max(nul, 0), StandardCharsets.UTF_8));
      check("native.normal-errno", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
    } finally {
      msg.close();
    }

    // ERANGE tiny span: rc 0 after the exact shim ellipsis rule.
    NativeSegment tiny = new NativeSegment(8);
    try {
      fillSentinel(tiny, 0, 8);
      DeviceErrno.set(DeviceErrno.EBADF);
      int rc = StrerrorOps.strerror(2, Addr.nativeAddr(tiny, 0), 8);
      byte[] bytes = readBytes(tiny, 0, 8);
      check("native.erange-rc", rc == 0, "rc=" + rc);
      check("native.erange-dots",
          bytes[4] == '.' && bytes[5] == '.' && bytes[6] == '.',
          "tail=" + bytes[4] + "," + bytes[5] + "," + bytes[6]);
      check("native.erange-nul", bytes[7] == 0, "b7=" + bytes[7]);
      check("native.erange-errno", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
    } finally {
      tiny.close();
    }

    // Invalid errnum: EINVAL passes through with libc's bytes untouched.
    NativeSegment unk = new NativeSegment(512);
    try {
      fillSentinel(unk, 0, 512);
      DeviceErrno.set(DeviceErrno.EBADF);
      int rc = StrerrorOps.strerror(0x3FFF_FFFF, Addr.nativeAddr(unk, 0), 512);
      byte[] bytes = readBytes(unk, 0, 512);
      int nul = -1;
      for (int i = 0; i < bytes.length; i++) {
        if (bytes[i] == 0) {
          nul = i;
          break;
        }
      }
      check("native.einval-rc", rc == DeviceErrno.EINVAL, "rc=" + rc);
      check("native.einval-nul", nul > 0, "nul=" + nul);
      check("native.einval-errno", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
    } finally {
      unk.close();
    }
  }

  /**
   * Fiber-path refusals: caller errors throw before any wait state
   * exists — the fiber stays RUNNING, unparked, with no waiter
   * leaked. Validation is shared with the direct leg; these rows pin
   * the pre-park boundary.
   */
  private static void requestRefusals() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      NativeSegment seg = new NativeSegment(32);
      try {
        String mNull = refusedMessage(() -> StrerrorOps.request(f, 2, null, 32));
        check("request.null-refuses", isRefused(mNull, "null Addr"), String.valueOf(mNull));
        Addr pure = Addr.pure(0);
        String mPure = refusedMessage(() -> StrerrorOps.request(f, 2, pure, 32));
        check("request.non-native-refuses", isRefused(mPure, "not a NATIVE"), String.valueOf(mPure));
        String mTiny = refusedMessage(
            () -> StrerrorOps.request(f, 2, Addr.nativeAddr(seg, 0), 3));
        check("request.buflen-3-refuses", isRefused(mTiny, "span"), String.valueOf(mTiny));
        String mOver = refusedMessage(
            () -> StrerrorOps.request(f, 2, Addr.nativeAddr(seg, 30), 8));
        check("request.span-refuses", isRefused(mOver, "span"), String.valueOf(mOver));
        check("request.fiber-untouched",
            f.state == FiberState.RUNNING && f.blockedOn == null && f.waitToken == null,
            "state=" + f.state);
        boolean leaked;
        synchronized (RtsLock.LOCK) {
          leaked = StrerrorOps.LANE.waiters.stream().anyMatch(w -> w.fiber == f);
        }
        check("request.no-waiter", !leaked, "waiter leaked");
      } finally {
        seg.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /**
   * Deterministic lane mechanics on a scratch non-starting lane: the
   * deferred-cancel declaration, in-flight NOT_INTERRUPTIBLE, and the
   * death path (fault + waiter removal + loud later submits). No
   * sleeps; the scratch fiber's parked state is simulated under the
   * lock because only request() parks, and request() uses the live
   * lane.
   */
  private static void laneMechanics() {
    check("lane.interruptibility",
        StrerrorOps.LANE.interruptibility() == Interruptibility.DEFERRED_TO_CALL_RETURN,
        String.valueOf(StrerrorOps.LANE.interruptibility()));
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      NativeSegment seg = new NativeSegment(32);
      try {
        StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerror-mech-test", false);
        WaitEdge edge = new WaitEdge(
            WaitEdge.Kind.SAFE_STRERROR,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            lane,
            f,
            7L);
        StrerrorOps.StrerrorTask task =
            new StrerrorOps.StrerrorTask(BoundTask.OwnerKind.POOL, f, edge, 2, seg, 0, 32);
        lane.submitTask(task);
        synchronized (RtsLock.LOCK) {
          lane.linkingTask = task;
          try {
            lane.link(f, edge);
          } finally {
            lane.linkingTask = null;
          }
          f.blockedOn = lane;
          f.waitToken = edge;
          f.state = FiberState.BLOCKED;
        }
        check("lane.cancel-defers",
            lane.cancel(f, edge) == CancelResult.NOT_INTERRUPTIBLE,
            "cancel did not defer");
        check("lane.cancel-keeps-waiter",
            f.blockedOn == lane && f.waitToken == edge && f.state == FiberState.BLOCKED,
            "wait undone by cancel");
        RuntimeException injected = new RuntimeException("injected death");
        lane.workerDied(injected);
        // Owner-applied fault: the worker settles the waiter, records
        // the message, and posts the normal handoff; it never
        // transitions the fiber itself, and the settled waiter stays
        // until the owner unlinks it at wake-apply time.
        check("lane.death-records",
            f.faultMessage() != null && f.faultMessage().contains("strerror worker died"),
            "fault=" + f.faultMessage());
        boolean settledKept;
        synchronized (RtsLock.LOCK) {
          settledKept = lane.waiters.size() == 1
              && lane.waiters.getFirst().fiber == f
              && lane.waiters.getFirst().settled();
        }
        check("lane.death-settles-kept", settledKept, "waiter unlinked pre-owner");
        check("lane.death-stays-blocked", f.state == FiberState.BLOCKED,
            "worker transitioned the fiber: " + f.state);
        boolean handoffPosted;
        synchronized (RtsLock.LOCK) {
          handoffPosted = s.caps.get(0).inbox.stream()
              .anyMatch(m -> m instanceof MessageHandOffComplete ho
                  && ho.target() == f && ho.payloadSlot() == null);
        }
        check("lane.death-posts-handoff", handoffPosted, "no null-slot handoff");
        // Fault-path completion-in-flight: BLOCKED with the handoff
        // posted but not yet applied — the settled waiter must keep
        // the snapshot ALWAYS_LIVE.
        String deathFlightDetail = "";
        RootSnapshot.ParkClass deathFlightPark = null;
        try {
          deathFlightPark = parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
        } catch (RootSnapshot.SnapshotFailedException e) {
          deathFlightDetail = String.valueOf(e.getMessage());
        }
        check("lane.death-inflight-always-live",
            deathFlightPark == RootSnapshot.ParkClass.ALWAYS_LIVE, deathFlightDetail);
        // Late async cancel through the async path: LOST, waiter kept,
        // snapshot still live — the fiber must not strand BLOCKED.
        CancelResult deathLate = f.clearBlockForAsync();
        check("lane.death-late-cancel-lost", deathLate == CancelResult.LOST,
            String.valueOf(deathLate));
        String deathLateDetail = "";
        RootSnapshot.ParkClass deathLatePark = null;
        try {
          deathLatePark = parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
        } catch (RootSnapshot.SnapshotFailedException e) {
          deathLateDetail = String.valueOf(e.getMessage());
        }
        check("lane.death-late-cancel-keeps-root",
            deathLatePark == RootSnapshot.ParkClass.ALWAYS_LIVE, deathLateDetail);
        s.caps.get(0).drainInbox();
        check("lane.death-wakes-ready", f.state == FiberState.READY
            && f.blockedOn == null && f.waitToken == null, "state=" + f.state);
        boolean unlinkedAtApply;
        synchronized (RtsLock.LOCK) {
          unlinkedAtApply = lane.waiters.isEmpty();
        }
        check("lane.death-owner-unlinks", unlinkedAtApply, "settled waiter leaked");
        s.stepCapability(0);
        check("lane.death-owner-done",
            f.state == FiberState.DONE && f.faultMessage() != null,
            "state=" + f.state);
        check("lane.death-owner-trace",
            s.trace.contains("fault " + f.id), s.trace.toString());
        check("lane.death-exit-fault", s.exitStatus() == Abi.EXIT_FAULT,
            "exit=" + s.exitStatus());
        boolean threw = false;
        try {
          lane.submitTask(
              new StrerrorOps.StrerrorTask(
                  BoundTask.OwnerKind.POOL,
                  f,
                  new WaitEdge(
                      WaitEdge.Kind.SAFE_STRERROR,
                      WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                      lane,
                      f,
                      8L),
                  2,
                  seg,
                  0,
                  32));
        } catch (IllegalStateException e) {
          threw = "strerror worker died".equals(e.getMessage());
        }
        check("lane.dead-submit-refuses", threw, "later submit admitted");
      } finally {
        seg.close();
      }
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /** Simulated park on a scratch lane: link plus BLOCKED state under the lock. */
  private static void linkSimulated(
      StrerrorOps.StrerrorLane lane, Fiber f, StrerrorOps.StrerrorTask task, WaitEdge edge) {
    synchronized (RtsLock.LOCK) {
      lane.linkingTask = task;
      try {
        lane.link(f, edge);
      } finally {
        lane.linkingTask = null;
      }
      f.blockedOn = lane;
      f.waitToken = edge;
      f.state = FiberState.BLOCKED;
    }
  }

  private static RootSnapshot.ParkClass parkOf(RootSnapshot snap, Fiber f) {
    for (RootSnapshot.FiberRoots roots : snap.fibers()) {
      if (roots.fiberId == f.id) {
        return roots.park;
      }
    }
    return null;
  }

  /**
   * Snapshot regression for the completion-in-flight interval: the
   * settled waiter stays until the owner unlinks it, so a snapshot
   * taken after the handoff posts but before the owner applies it
   * still classifies the parked fiber ALWAYS_LIVE. Deterministic on
   * a scratch non-starting lane (no worker): link, snapshot live,
   * complete directly, snapshot the interval, then drain and step to
   * DONE. An unpaired park (lane without the typed token) still
   * fails the snapshot loudly.
   */
  private static void snapshotInflight() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(512);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerror-snap-test", false);
      WaitEdge edge = new WaitEdge(
          WaitEdge.Kind.SAFE_STRERROR,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          lane,
          f,
          11L);
      StrerrorOps.StrerrorTask task =
          new StrerrorOps.StrerrorTask(BoundTask.OwnerKind.POOL, f, edge, 2, seg, 0, 512);
      lane.submitTask(task);
      linkSimulated(lane, f, task, edge);
      s.block(f);
      String liveDetail = "";
      RootSnapshot.ParkClass livePark = null;
      try {
        livePark = parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
      } catch (RootSnapshot.SnapshotFailedException e) {
        liveDetail = String.valueOf(e.getMessage());
      }
      check("snap.live-always-live",
          livePark == RootSnapshot.ParkClass.ALWAYS_LIVE, liveDetail);
      lane.complete(task, 0);
      boolean inFlight;
      synchronized (RtsLock.LOCK) {
        inFlight = f.state == FiberState.BLOCKED
            && lane.waiters.size() == 1
            && lane.waiters.getFirst().settled();
      }
      check("snap.interval-frozen", inFlight, "handoff applied early or waiter lost");
      String flightDetail = "";
      RootSnapshot.ParkClass flightPark = null;
      try {
        flightPark = parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
      } catch (RootSnapshot.SnapshotFailedException e) {
        flightDetail = String.valueOf(e.getMessage());
      }
      check("snap.inflight-always-live",
          flightPark == RootSnapshot.ParkClass.ALWAYS_LIVE, flightDetail);
      // Failing-first proxy for the pre-fix removal: a BLOCKED fiber
      // whose waiter was dropped before the owner applied the wake
      // (exactly the old complete/fault order) must fail the
      // snapshot. The waiter is restored by re-linking so the
      // lifecycle below still exercises the real unlink path.
      synchronized (RtsLock.LOCK) {
        lane.waiters.clear();
      }
      boolean staleThrew = false;
      String staleDetail = "";
      try {
        new RootSnapshot.Builder().addFiber(f).build();
      } catch (RootSnapshot.SnapshotFailedException e) {
        staleThrew = String.valueOf(e.getMessage()).contains("without an active request");
        staleDetail = String.valueOf(e.getMessage());
      }
      check("snap.stale-refuses", staleThrew, staleDetail);
      linkSimulated(lane, f, task, edge);
      synchronized (RtsLock.LOCK) {
        lane.waiters.getFirst().task.trySettle();
      }
      // Late async cancel through the async path: LOST, waiter kept,
      // snapshot still live — the fiber must not strand BLOCKED.
      CancelResult lateCancel = f.clearBlockForAsync();
      check("snap.late-cancel-lost", lateCancel == CancelResult.LOST,
          String.valueOf(lateCancel));
      String lateDetail = "";
      RootSnapshot.ParkClass latePark = null;
      try {
        latePark = parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
      } catch (RootSnapshot.SnapshotFailedException e) {
        lateDetail = String.valueOf(e.getMessage());
      }
      check("snap.late-cancel-keeps-root",
          latePark == RootSnapshot.ParkClass.ALWAYS_LIVE, lateDetail);
      Fiber g = s.newFiber(0);
      g.next = ContinueResume.frame();
      synchronized (RtsLock.LOCK) {
        g.blockedOn = lane;
        g.waitToken = null;
        g.state = FiberState.BLOCKED;
      }
      s.block(g);
      boolean threw = false;
      String negDetail = "";
      try {
        new RootSnapshot.Builder().addFiber(g).build();
      } catch (RootSnapshot.SnapshotFailedException e) {
        threw = String.valueOf(e.getMessage()).contains("unpaired strerror park");
        negDetail = String.valueOf(e.getMessage());
      }
      check("snap.unpaired-refuses", threw, negDetail);
      synchronized (RtsLock.LOCK) {
        g.blockedOn = null;
        g.state = FiberState.DONE;
      }
      s.caps.get(0).drainInbox();
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("snap.settled-completes",
          f.state == FiberState.DONE && f.w[0] == 0L,
          "state=" + f.state + " w0=" + f.w[0]);
    } finally {
      seg.close();
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /**
   * Shutdown-path unlink: a MessageShutdown queued while the fiber is
   * parked, with the native request completing before the drain,
   * detaches the exact waiter. The shutdown transition READies the
   * fiber and the later handoff noops — without the exact-token
   * cleanup the settled waiter would stay retained. No production
   * MessageShutdown producer exists; this pins the harness path.
   */
  private static void shutdownUnlink() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(512);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerror-shut-test", false);
      WaitEdge edge = new WaitEdge(
          WaitEdge.Kind.SAFE_STRERROR,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          lane,
          f,
          13L);
      StrerrorOps.StrerrorTask task =
          new StrerrorOps.StrerrorTask(BoundTask.OwnerKind.POOL, f, edge, 2, seg, 0, 512);
      lane.submitTask(task);
      linkSimulated(lane, f, task, edge);
      s.block(f);
      s.postToOwner(f, new MessageShutdown(f));
      lane.complete(task, 0);
      s.caps.get(0).drainInbox();
      check("shut.ready", f.state == FiberState.READY, "state=" + f.state);
      check("shut.detached", f.blockedOn == null && f.waitToken == null,
          "blockedOn=" + f.blockedOn + " token=" + f.waitToken);
      boolean unlinked;
      synchronized (RtsLock.LOCK) {
        unlinked = lane.waiters.isEmpty();
      }
      check("shut.waiter-unlinked", unlinked, "settled waiter retained after shutdown");
    } finally {
      seg.close();
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /**
   * Live roundtrips through the scheduler: request BLOCKs and parks
   * off the run queue releasing the capability; the worker completes
   * with the INT32 answer in w[0] and the message bytes; the fiber
   * resumes to DONE with errno preserved. Covers the zero and the
   * nonzero (EINVAL) answer and probes that live REF+WORD registers
   * survive the hop untouched. The completion wait drives the owner
   * inbox while bounded (5s) and fails loudly instead of hanging.
   */
  private static void fiberRoundtrip() {
    Scheduler s = new Scheduler(1);
    try {
      roundtripOnce(s, 2, 0L, "zero");
      roundtripOnce(s, 0x3FFF_FFFF, (long) DeviceErrno.EINVAL, "einval");
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /**
   * Scheduled-fiber request/resume leg (W14-2): the entry runs mounted on
   * the capability scratch, stages live registers, parks (unmounting to
   * the zero-length lanes), and the resume captures the worker-staged
   * answer plus the preserved registers while still mounted, before
   * returning DONE. Post-DONE the lanes are detached and released, so the
   * captures are the only observable record — same values, same
   * assertions as the direct-register reads they replace.
   */
  private static final class ScheduledStrerror extends Code {
    final NativeSegment seg;
    final int errnum;
    final Info reqInfo;
    final Info resumeInfo;
    Object liveRef;
    int requestStatus = Integer.MIN_VALUE;
    // Park-phase snapshot taken synchronously in run(0) right after
    // request() returns: the worker can complete fast enough that the
    // dispatching step applies the wake before this thread's next line,
    // so post-step reads of state/blockedOn/waitToken would race.
    // Only owner paths mutate these fields, hence the capture is exact.
    FiberState parkedState;
    boolean parkedMounted = true;
    Object parkedBlockedOn;
    Object parkedWaitToken;
    boolean parkedOnRunq = true;
    long seenW0 = Long.MIN_VALUE;
    Object seenR1;
    long seenW1 = Long.MIN_VALUE;

    ScheduledStrerror(NativeSegment seg, int errnum) {
      this.seg = seg;
      this.errnum = errnum;
      this.reqInfo =
          Info.block(this, 0, Abi.RETURN_POINT, "strerror-roundtrip-req", 0, 1, 0, 0);
      this.resumeInfo =
          Info.block(this, 1, Abi.RETURN_POINT, "strerror-roundtrip-resume", 2, 2, 0, 0);
    }

    @Override
    public Info info(int label) {
      return label == 1 ? resumeInfo : reqInfo;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        seenW0 = f.w[0];
        seenR1 = f.r[1];
        seenW1 = f.w[1];
        return Abi.DONE;
      }
      liveRef = new Object();
      f.r[1] = liveRef;
      f.w[1] = 0x1234_5678_9ABL;
      f.next = resumeInfo;
      int st = StrerrorOps.request(f, errnum, Addr.nativeAddr(seg, 0), 512);
      requestStatus = st;
      parkedState = f.state;
      parkedMounted = f.isMounted();
      parkedBlockedOn = f.blockedOn;
      parkedWaitToken = f.waitToken;
      parkedOnRunq = f.scheduler.caps.get(f.capId).runq.contains(f);
      return st;
    }
  }

  private static void roundtripOnce(Scheduler s, int errnum, long expectW0, String tag) {
    NativeSegment msg = new NativeSegment(512);
    try {
      fillSentinel(msg, 0, 512);
      DeviceErrno.set(DeviceErrno.EBADF);
      // A scheduled fiber: unmounted until the dispatch mount, parked
      // (unmounted) across the worker hop, remounted for the resume.
      // StrerrorOps.request is an in-block primop entrypoint, so it runs
      // inside the mounted entry block, not directly on this thread.
      Fiber parent = s.newRoot(0, 1000, 100, false, ContinueResume.frame(), false);
      ScheduledStrerror code = new ScheduledStrerror(msg, errnum);
      Fiber f = s.forkConfigured(parent, code.reqInfo, tag, 0, false);
      int dispatchGuard = 20;
      while (code.requestStatus == Integer.MIN_VALUE && dispatchGuard-- > 0) {
        s.stepCapability(0);
      }
      check("roundtrip." + tag + ".block",
          code.requestStatus == Abi.BLOCK, "st=" + code.requestStatus);
      check("roundtrip." + tag + ".parked",
          code.parkedState == FiberState.BLOCKED && !code.parkedMounted && !code.parkedOnRunq,
          "state=" + code.parkedState + " mounted=" + code.parkedMounted
              + " onRunq=" + code.parkedOnRunq);
      check("roundtrip." + tag + ".blocked-on-lane",
          code.parkedBlockedOn == StrerrorOps.LANE,
          String.valueOf(code.parkedBlockedOn));
      check("roundtrip." + tag + ".edge-kind",
          code.parkedWaitToken instanceof WaitEdge edge
              && edge.kind == WaitEdge.Kind.SAFE_STRERROR,
          String.valueOf(code.parkedWaitToken));
      long deadline = System.nanoTime() + 5_000_000_000L;
      boolean parked = true;
      while (parked && System.nanoTime() < deadline) {
        s.caps.get(0).drainInbox();
        synchronized (RtsLock.LOCK) {
          parked = f.state == FiberState.BLOCKED;
        }
        if (parked) {
          java.util.concurrent.locks.LockSupport.parkNanos(1_000_000L);
        }
      }
      check("roundtrip." + tag + ".completed", !parked, "state=" + f.state);
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("roundtrip." + tag + ".resume-done",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null
              && f.faultMessage() == null,
          "state=" + f.state + " fault=" + f.faultMessage());
      check("roundtrip." + tag + ".w0", code.seenW0 == expectW0, "w0=" + code.seenW0);
      check("roundtrip." + tag + ".live-ref", code.seenR1 == code.liveRef, "ref moved");
      check("roundtrip." + tag + ".live-word", code.seenW1 == 0x1234_5678_9ABL,
          "w1=" + code.seenW1);
      byte[] bytes = readBytes(msg, 0, 512);
      int nul = -1;
      for (int i = 0; i < bytes.length; i++) {
        if (bytes[i] == 0) {
          nul = i;
          break;
        }
      }
      check("roundtrip." + tag + ".message-nul", nul > 0, "nul=" + nul);
      check("roundtrip." + tag + ".errno", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      check("roundtrip." + tag + ".cancel-lost",
          StrerrorOps.LANE.cancel(f, f.waitToken) == CancelResult.LOST,
          "post-completion cancel is not LOST");
    } finally {
      msg.close();
    }
  }
}
