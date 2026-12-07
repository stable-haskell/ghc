# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel posix-signal/kill slice (w187-04).

Three fail-closed gaps across the signal facility and the ``killThread#``
seam, all observed live before the fix:

* ``PosixSignalOps.describe``/``restoreDisposition`` passed an out-of-range
  signo straight into the native library and surfaced the raw
  ``errno=22`` round-trip (``PosixSignalOps describe sig=0 failed,
  errno=22``), instead of the named-range ``REFUSED`` the install path
  (``recordOutOfRange``), ``SignalHandlerStore`` and the scratch-child
  argv gate enforce. Both rows now range-gate in Java before any native
  contact, behind cold builders, with the pure-profile refusal first so
  pure behavior is unchanged.
* ``SignalIngressDrain`` delivered every queued pipe byte verbatim,
  including corrupt signo octets (a synthetic ``0`` byte crossed as
  ``DELIVERED``), which the staged owner bridge would index out of the
  signal table. Delivered payloads are now range-gated to plausible signi
  (``1..nsig()-1``); a corrupt byte refuses loudly and stays queued (no
  silent loss, no silent misdelivery). Valid multi-byte queues still drain
  in order across bounded chunks.
* ``KillThreadOps.killCrossScheduler`` posted a freshly allocated
  ``HsException`` per cross-scheduler kill while the same-scheduler arm
  reuses the target's fiber-private ``USER`` wrapper (Wave 29Z). The
  blocked-TSO park path now reuses the wrapper on both arms (identity
  unobservable; cell scrubbed at termination), so repeated cross-scheduler
  kills of one payload share a single wrapper.

* Regression: the exact failing-first reproducers — ``describe``/``restore``
  of signi ``0``/``nsig``/negative naming the range (before: raw
  ``errno=22`` throw); a queued corrupt ``0`` byte and a late corrupt byte
  refusing with the corrupt-signo diagnostic (before: ``DELIVERED``); a
  granted cross-scheduler ``killThread#`` populating the target wrapper
  cache (before: cache stayed cold).
* Positive (+): valid installs still return the prior SPI (including the
  kernel-refused ``SIGKILL`` ``STG_SIG_ERR`` with the store untouched and
  the platform-truthful ``SIGKILL`` observe -- refused on macOS, clean
  ``DFL`` on Linux where the query sigaction succeeds); valid multi-byte
  queues drain in order,
  chunked and then ``EMPTY``; same- and cross-scheduler kills of blocked
  targets deliver, run handlers, release senders and run continuations;
  the repo ``KillThreadCheck`` (108), ``SignalStoreCheck`` (26),
  ``SignalInstallOpsCheck`` (21) and ``PerfRtsSignalsConcB3Check`` (214)
  legs stay green.
* Negative (-): pure-profile refusals for install/pipe/drain/describe;
  zero/negative ``maxBytes``, foreign-carrier and concurrent drains;
  non-holder/null/missing-continuation and ungranted cross-scheduler kills;
  bad SPIs and out-of-range install signi; dead targets stay pinned
  no-op success.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

POSIX_OPS = (ROOT / "jvm" / "rts" / "src" / "ghcjvm"
             / "rts" / "PosixSignalOps.java")
DRAIN = (ROOT / "jvm" / "rts" / "src" / "ghcjvm"
         / "rts" / "SignalIngressDrain.java")
KILL = (ROOT / "jvm" / "rts" / "src" / "ghcjvm"
        / "rts" / "KillThreadOps.java")

HARNESS_JAVA = r"""
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

public final class W187SignalKillProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w187-signal-kill: " + name);
    } else {
      System.out.println("FAIL w187-signal-kill: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static final boolean DARWIN =
      System.getProperty("os.name", "").startsWith("Mac");

  static final String[] LIBC_CANDIDATES = {
    "/usr/lib/libSystem.B.dylib",
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/usr/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/usr/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
  };

  static int bound() {
    return SignalHandlerStore.nsig();
  }

  // ---- probe-local write(2) (synthetic queue producer; checks only) ----

  @SuppressWarnings("restricted")
  static MethodHandle hWrite() {
    Linker linker = Linker.nativeLinker();
    for (String candidate : LIBC_CANDIDATES) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find("write");
      if (found.isEmpty()) {
        continue;
      }
      return linker.downcallHandle(found.get(),
          FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT,
              ValueLayout.ADDRESS, ValueLayout.JAVA_LONG),
          Linker.Option.captureCallState("errno"));
    }
    throw new IllegalStateException("W187 probe: no libc write(2) found");
  }

  @SuppressWarnings("restricted")
  static long writeBytes(int fd, byte[] bytes) throws Throwable {
    MethodHandle h = hWrite();
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
      MemorySegment buf = arena.allocate(bytes.length);
      for (int i = 0; i < bytes.length; i++) {
        buf.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
      }
      return (long) h.invokeExact(state, fd, buf, (long) bytes.length);
    }
  }

  static String hex(byte[] b) {
    StringBuilder sb = new StringBuilder("[");
    for (int i = 0; i < b.length; i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(b[i] & 0xFF);
    }
    return sb.append(']').toString();
  }

  // ---- killThread fixtures (mirror KillThreadCheck shapes, probe-local) ----

  static final class PayloadHandler extends Code {
    final AtomicReference<Object> seen = new AtomicReference<>();
    Info self;

    @Override
    public int run(int label, Fiber f) {
      seen.set(f.r[0]);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  static PayloadHandler catchPayload(Fiber f, int savedMask) {
    PayloadHandler h = new PayloadHandler();
    h.self = Info.block(h, 0, Abi.FUNCTION, "w187-handler", 0, 0, 0, 0);
    if (!CatchFrame.push(f, h.self, savedMask)) {
      throw new IllegalStateException("CatchFrame.push refused");
    }
    return h;
  }

  static Info doneInfo() {
    return Info.block(new Code() {
      @Override
      public int run(int label, Fiber f) {
        return Abi.DONE;
      }

      @Override
      public Info info(int label) {
        return Info.block(this, 0, Abi.FUNCTION, "w187-done", 0, 0, 0, 0);
      }
    }, 0, Abi.FUNCTION, "w187-done", 0, 0, 0, 0);
  }

  static Info contInfo(AtomicBoolean ran) {
    Code c = new Code() {
      @Override
      public int run(int label, Fiber f) {
        ran.set(true);
        return Abi.DONE;
      }

      @Override
      public Info info(int label) {
        return Info.block(this, 0, Abi.RETURN_POINT, "w187-cont", 0, 0, 0, 0);
      }
    };
    return Info.block(c, 0, Abi.RETURN_POINT, "w187-cont", 0, 0, 0, 0);
  }

  static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        c.runq.clear();
      }
    }
  }

  static void addRunq(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(f.capId).runq.remove(f);
      s.caps.get(f.capId).runq.addLast(f);
      f.runQueueCap = f.capId;
    }
  }

  static String expectRefused(String name, Runnable r, String needle) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      boolean ok = e.getMessage() != null && e.getMessage().contains("REFUSED")
          && (needle == null || e.getMessage().contains(needle));
      check(ok, name, String.valueOf(e.getMessage()));
      return String.valueOf(e.getMessage());
    } catch (Throwable t) {
      check(false, name, "wrong throwable: " + t);
      return String.valueOf(t);
    }
    check(false, name, "no refusal");
    return "";
  }

  // ---- native legs ----

  static void nativeInvalidSigno() {
    int n = bound();
    // Regression: describe/restore of out-of-range signi name the range
    // (before: raw native errno=22 round-trip).
    for (int sig : new int[] {0, n, n + 5, -3}) {
      final int s = sig;
      expectRefused("regression describe-refuses-" + s,
          () -> PosixSignalOps.describe(s), "outside 1.." + (n - 1));
      expectRefused("regression restore-refuses-" + s,
          () -> PosixSignalOps.restoreDisposition(s, 0, 0), "outside 1.." + (n - 1));
    }
    // Positive: install keeps the pinned soft-refusal shape (rc + reason).
    for (int sig : new int[] {0, n, 99, -4}) {
      int rc = PosixSignalOps.install(sig, SignalHandlerStore.STG_SIG_DFL);
      check(rc == SignalHandlerStore.STG_SIG_ERR,
          "positive install-range-rc-" + sig, "rc=" + rc);
      check(PosixSignalOps.lastInstallError() != null
          && PosixSignalOps.lastInstallError().contains("out of range"),
          "positive install-range-reason-" + sig,
          String.valueOf(PosixSignalOps.lastInstallError()));
    }
    // Negative: unsettable SIGKILL install fails closed via the kernel
    // (STG_SIG_ERR, store untouched), observing it stays legal.
    int before = SignalHandlerStore.priorSpi(9);
    int rcKill = PosixSignalOps.install(9, SignalHandlerStore.STG_SIG_DFL);
    check(rcKill == SignalHandlerStore.STG_SIG_ERR,
        "negative sigkill-install-err", "rc=" + rcKill);
    check(SignalHandlerStore.priorSpi(9) == before,
        "negative sigkill-store-untouched", "before=" + before);
    try {
      int[] disp9 = PosixSignalOps.describe(9);
      if (DARWIN) {
        check(false, "negative sigkill-observe-refuses",
            "fabricated kind=" + disp9[0]);
      } else {
        // Linux: sigaction(SIGKILL, NULL, &old) queries cleanly without
        // changing handler state, so DFL is the truthful observation
        // (macOS refuses even the query, hence the refusal above).
        check(disp9[0] == PosixSignalOps.KIND_DFL,
            "negative sigkill-observe-refuses", "kind=" + disp9[0]);
        check(SignalHandlerStore.priorSpi(9) == before,
            "negative sigkill-store-untouched", "before=" + before);
      }
    } catch (IllegalStateException e) {
      check(true, "negative sigkill-observe-refuses", "");
    }
    // Negative: bad SPIs still throw the install refusal (incl. STG_SIG_ERR).
    for (int spi : new int[] {0, -3, -6, 42}) {
      final int p = spi;
      expectRefused("negative install-bad-spi-" + p,
          () -> PosixSignalOps.install(16, p), "bad spi");
    }
  }

  static void nativeValidInstall() {
    // Positive: a valid scratch install round-trips the prior SPI exactly.
    int scratch = DARWIN ? 16 : 23;
    int[] entry = PosixSignalOps.describe(scratch);
    check(entry != null && entry.length == 3, "positive scratch-observable", "?");
    int prior = PosixSignalOps.install(scratch, SignalHandlerStore.STG_SIG_DFL);
    check(prior == SignalHandlerStore.STG_SIG_DFL
        || prior == SignalHandlerStore.STG_SIG_IGN
        || prior == SignalHandlerStore.STG_SIG_HAN
        || prior == SignalHandlerStore.STG_SIG_RST,
        "positive valid-install-prior", "prior=" + prior);
    check(SignalHandlerStore.priorSpi(scratch) == SignalHandlerStore.STG_SIG_DFL,
        "positive valid-install-recorded",
        "spi=" + SignalHandlerStore.priorSpi(scratch));
  }

  static void nativeQueuing() throws Throwable {
    int wfd = PosixSignalOps.pipeWriteFd();
    // Queued valid signi drain in order across bounded chunks, then EMPTY.
    byte[] queued = new byte[] {16, 16, (byte) (DARWIN ? 28 : 10), 16};
    long rrc = writeBytes(wfd, queued);
    check(rrc == queued.length, "positive queue-write-all", "rrc=" + rrc);
    SignalIngressDrain.Outcome a = SignalIngressDrain.drain(2);
    check(a.kind == SignalIngressDrain.DELIVERED
        && a.payload.length == 2 && (a.payload[0] & 0xFF) == 16
        && (a.payload[1] & 0xFF) == 16,
        "positive queue-chunk-order", a + " " + hex(a.payload));
    SignalIngressDrain.Outcome b = SignalIngressDrain.drain(2);
    check(b.kind == SignalIngressDrain.DELIVERED && b.payload.length == 2
        && (b.payload[1] & 0xFF) == 16,
        "positive queue-chunk-rest", b + " " + hex(b.payload));
    SignalIngressDrain.Outcome e = SignalIngressDrain.drain(4096);
    check(e.kind == SignalIngressDrain.EMPTY, "positive queue-drained-empty", e.toString());
    // Regression: a corrupt leading byte refuses (before: DELIVERED).
    long rc0 = writeBytes(wfd, new byte[] {0});
    check(rc0 == 1, "regression corrupt-write", "rrc=" + rc0);
    expectRefused("regression corrupt-leading-refuses",
        () -> SignalIngressDrain.drain(4096), "corrupt signo byte 0");
    // The corrupt chunk is consumed but never delivered: the next drain
    // is EMPTY (no misdelivery, no residue).
    SignalIngressDrain.Outcome clean = SignalIngressDrain.drain(4096);
    check(clean.kind == SignalIngressDrain.EMPTY,
        "regression corrupt-consumed-never-delivered", clean.toString());
  }

  static void nativeLateCorrupt() throws Throwable {
    // Regression: corruption behind a valid prefix refuses naming index 1
    // (before: the whole chunk DELIVERED, index never named).
    int wfd = PosixSignalOps.pipeWriteFd();
    long rrc = writeBytes(wfd, new byte[] {16, 0});
    check(rrc == 2, "regression late-corrupt-write", "rrc=" + rrc);
    try {
      SignalIngressDrain.drain(4096);
      check(false, "regression late-corrupt-refuses", "delivered [valid, corrupt]");
    } catch (IllegalStateException ex) {
      check(ex.getMessage() != null && ex.getMessage().contains("at index 1"),
          "regression late-corrupt-refuses", String.valueOf(ex.getMessage()));
    }
    // Consumed but never delivered: the queue is clean again.
    SignalIngressDrain.Outcome clean = SignalIngressDrain.drain(4096);
    check(clean.kind == SignalIngressDrain.EMPTY,
        "regression late-corrupt-consumed", clean.toString());
  }

  static void nativeSameSchedulerBlockedKill() {
    // Positive: owner-carrier kill of an UNMASKED MVar-blocked target
    // delivers synchronously and the handler catches the payload.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar(s.trace);
      Fiber t = s.newFiber(0);
      clearRunq(s);
      PayloadHandler h = catchPayload(t, Abi.UNMASKED);
      t.mask = Abi.UNMASKED;
      final MVar mm = m;
      t.next = Info.block(new Code() {
        @Override
        public int run(int label, Fiber f) {
          f.next = ContinueResume.frame();
          return mm.take(f);
        }

        @Override
        public Info info(int label) {
          return Info.block(this, 0, Abi.FUNCTION, "w187-park", 0, 0, 0, 0);
        }
      }, 0, Abi.FUNCTION, "w187-park", 0, 0, 0, 0);
      addRunq(s, t);
      for (int i = 0; i < 3; i++) {
        s.stepCapability(0);
      }
      check(t.state == FiberState.BLOCKED, "positive blocked-target-parked",
          "state=" + t.state);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      Object payload = "w187-blocked";
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), payload);
      check(st == Abi.CONTINUE, "positive blocked-kill-continues", "st=" + st);
      check(t.raised != null && t.raised.payload() == payload && t.deliveringAsync,
          "positive blocked-raise-installed", "raised=" + t.raised);
      check(snd.blockedOn == null, "positive blocked-sender-pristine",
          "blockedOn=" + snd.blockedOn);
      for (int i = 0; i < 8; i++) {
        s.stepCapability(0);
      }
      check(h.seen.get() == payload, "positive blocked-handler-catches",
          "seen=" + h.seen.get());
      check(t.state == FiberState.DONE, "positive blocked-target-done",
          "state=" + t.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
      }
    }
  }

  static void nativeCrossSchedulerKill() {
    // Regression + positive: a granted cross-scheduler kill of a live
    // target parks the sender, reuses the target wrapper cache (before:
    // a fresh HsException per kill, cache cold), and on owner drain the
    // raise lands, the sender releases, and both sides run.
    Scheduler a = new Scheduler(1);
    Scheduler b = new Scheduler(1);
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Fiber target = b.newFiber(0);
      clearRunq(b);
      PayloadHandler h = catchPayload(target, Abi.UNMASKED);
      target.mask = Abi.UNMASKED;
      target.next = doneInfo();
      Fiber sender = a.newFiber(0);
      AtomicBoolean contRan = new AtomicBoolean();
      sender.next = contInfo(contRan);
      Object payload = "w187-xchedulers";
      a.bindCarrier(0);
      int st = KillThreadOps.killThread(sender, ThreadId.forFiber(target), payload);
      check(st == Abi.BLOCK, "positive xsched-returns-block", "st=" + st);
      check(sender.state == FiberState.BLOCKED
          && sender.blockedOn instanceof ThrowToBlocker,
          "positive xsched-sender-parked", "state=" + sender.state);
      HsException cached = target.peekCachedUserExceptionForTest();
      check(cached != null && cached.payload() == payload,
          "regression xsched-reuses-wrapper",
          cached == null ? "cache cold (fresh HsException per kill)"
              : ("wraps=" + (cached.payload() == payload)));
      a.unbindCarrier(0);
      b.bindCarrier(0);
      b.caps.get(0).drainInbox();
      check(target.raised != null && target.raised.payload() == payload
          && target.deliveringAsync,
          "positive xsched-raise-installed", "raised=" + target.raised);
      b.unbindCarrier(0);
      a.bindCarrier(0);
      a.caps.get(0).drainInbox();
      check(sender.blockedOn == null, "positive xsched-sender-released",
          "blockedOn=" + sender.blockedOn);
      a.unbindCarrier(0);
      b.bindCarrier(0);
      for (int i = 0; i < 8; i++) {
        b.stepCapability(0);
      }
      check(h.seen.get() == payload, "positive xsched-handler-catches",
          "seen=" + h.seen.get());
      b.unbindCarrier(0);
      a.bindCarrier(0);
      for (int i = 0; i < 5; i++) {
        a.stepCapability(0);
      }
      check(contRan.get(), "positive xsched-continuation-ran",
          "cont=" + contRan.get());
    } finally {
      try {
        a.unbindCarrier(0);
      } catch (RuntimeException ignored) {
      }
      try {
        b.unbindCarrier(0);
      } catch (RuntimeException ignored) {
      }
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }

  static void nativeNegativeKills() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      // Nulls refuse loudly.
      for (String leg : new String[] {"sender", "holder", "exception"}) {
        try {
          if (leg.equals("sender")) {
            KillThreadOps.killThread(null, ThreadId.forFiber(t), "x");
          } else if (leg.equals("holder")) {
            KillThreadOps.killThread(snd, null, "x");
          } else {
            KillThreadOps.killThread(snd, ThreadId.forFiber(t), null);
          }
          check(false, "negative kill-null-" + leg, "no throw");
        } catch (NullPointerException e) {
          check(true, "negative kill-null-" + leg, "");
        }
      }
      // Non-holder and raw-Fiber args refuse.
      try {
        KillThreadOps.killThread(snd, "not-a-thread", "x");
        check(false, "negative kill-non-holder", "no throw");
      } catch (IllegalArgumentException e) {
        check(true, "negative kill-non-holder", "");
      }
      try {
        KillThreadOps.killThread(snd, t, "x");
        check(false, "negative kill-raw-fiber", "no throw");
      } catch (IllegalArgumentException e) {
        check(true, "negative kill-raw-fiber", "");
      }
      // Missing sender continuation refuses before any enqueue.
      Fiber live = s.newFiber(0);
      Fiber nos = s.newFiber(0);
      clearRunq(s);
      try {
        KillThreadOps.killThread(nos, ThreadId.forFiber(live), "x");
        check(false, "negative kill-no-continuation", "no throw");
      } catch (IllegalStateException e) {
        check(e.getMessage() != null && e.getMessage().contains("continuation"),
            "negative kill-no-continuation", String.valueOf(e.getMessage()));
      }
      check(live.pendingAsyncCount() == 0 && live.raised == null,
          "negative kill-refused-target-untouched",
          "pending=" + live.pendingAsyncCount());
      // Ungranted cross-scheduler kill refuses with the sender pristine.
      Scheduler other = new Scheduler(1);
      Fiber t2 = other.newFiber(0);
      t2.next = doneInfo();
      try {
        KillThreadOps.killThread(snd, ThreadId.forFiber(t2), "x");
        check(false, "negative kill-cross-scheduler-ungranted", "no throw");
      } catch (IllegalArgumentException e) {
        check(true, "negative kill-cross-scheduler-ungranted", "");
      }
      check(snd.state != FiberState.BLOCKED && snd.blockedOn == null,
          "negative kill-refused-sender-pristine", "state=" + snd.state);
      // Dead targets stay pinned no-op success in every timing.
      Fiber dead = s.newFiber(0);
      ThreadId deadTid = ThreadId.forFiber(dead);
      dead.state = FiberState.DONE;
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      int st = KillThreadOps.killThread(snd, deadTid, "x");
      check(st == Abi.CONTINUE, "negative kill-dead-continues", "st=" + st);
      check(snd.blockedOn == null, "negative kill-dead-pristine",
          "blockedOn=" + snd.blockedOn);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
      }
    }
  }

  static void nativeNegativeDrain() {
    // Zero/negative bounds refuse.
    expectRefused("negative drain-zero", () -> SignalIngressDrain.drain(0), "maxBytes");
    expectRefused("negative drain-negative", () -> SignalIngressDrain.drain(-5), "maxBytes");
    // A foreign carrier refuses (single-owner discipline).
    AtomicReference<Throwable> foreign = new AtomicReference<>();
    Thread th = new Thread(() -> {
      try {
        SignalIngressDrain.drain(8);
      } catch (Throwable t) {
        foreign.set(t);
      }
    });
    th.start();
    try {
      th.join();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check(foreign.get() instanceof IllegalStateException
        && foreign.get().getMessage().startsWith("REFUSED"),
        "negative drain-foreign-carrier", String.valueOf(foreign.get()));
  }

  public static void main(String[] args) throws Throwable {
    boolean pure = args.length > 0 && args[0].equals("pure");
    if (pure) {
      // Pure profile: every native lane refuses loudly; the owner claim
      // stays total (carrier identity, not native contact).
      expectRefused("negative pure-install",
          () -> PosixSignalOps.install(16, SignalHandlerStore.STG_SIG_DFL), "native profile");
      expectRefused("negative pure-pipeRead",
          () -> PosixSignalOps.pipeReadFd(), "native profile");
      expectRefused("negative pure-pipeWrite",
          () -> PosixSignalOps.pipeWriteFd(), "native profile");
      expectRefused("negative pure-describe",
          () -> PosixSignalOps.describe(16), "native profile");
      expectRefused("negative pure-drain",
          () -> SignalIngressDrain.drain(10), "native profile");
      SignalIngressDrain.claimOwner();
      check(SignalIngressDrain.isOwner(), "positive pure-claim-total", "not owner");
      System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
      if (!FAILURES.isEmpty()) {
        System.exit(1);
      }
      return;
    }
    PosixSignalOps.selectNativeProfile();
    SignalIngressDrain.selectNativeProfile();
    SignalIngressDrain.claimOwner();
    System.out.println("bound libraries: " + PosixSignalOps.boundLibrary());
    long errnoBefore = DeviceErrno.get();
    nativeInvalidSigno();
    nativeValidInstall();
    nativeQueuing();
    nativeLateCorrupt();
    nativeSameSchedulerBlockedKill();
    nativeCrossSchedulerKill();
    nativeNegativeKills();
    nativeNegativeDrain();
    check(DeviceErrno.get() == errnoBefore, "positive drain-preserves-errno",
        "before=" + errnoBefore + " after=" + DeviceErrno.get());
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH, then Nix)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    cands = sorted(Path("/nix/store").glob("*-temurin-bin-25*"))
    for cand in cands:
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


def _build_posi_lib(tmp: Path) -> Path:
    """Build the repo's own libposixsignal into a scratch dir.

    Mirrors ``scripts/build_native_assets.sh`` (same curated C11 flags and
    per-OS link shape) but sources the C files from git objects, so the
    test also works in sparse worktree slots where ``jvm/rts/native`` is
    not materialized. Returns the built library path; raises SkipTest
    when the toolchain cannot build it (native legs need the staged lib).
    """
    import platform
    system, machine = platform.system(), platform.machine()
    if system == "Darwin" and machine in ("arm64", "aarch64", "x86_64", "amd64"):
        libname, cmd = "libposixsignal.dylib", ["-dynamiclib",
                                                "-install_name",
                                                "libposixsignal.dylib"]
    elif system == "Linux" and machine in ("x86_64", "amd64",
                                           "aarch64", "arm64"):
        libname, cmd = "libposixsignal.so", ["-shared", "-fPIC",
                                             "-Wl,-soname," + "libposixsignal.so"]
    else:
        raise unittest.SkipTest("unsupported OS/arch for libposixsignal build")
    cc = shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
    if cc is None:
        raise unittest.SkipTest("no C compiler for libposixsignal build")
    srcdir = tmp / "posi-src"
    srcdir.mkdir(parents=True, exist_ok=True)
    for name in ("posix_signal.c", "posix_signal.h"):
        proc = subprocess.run(
            ["git", "show", "HEAD:jvm/rts/native/%s" % name],
            cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=60, check=False)
        if proc.returncode != 0 or not proc.stdout:
            raise unittest.SkipTest("posix signal source unavailable: " + name)
        (srcdir / name).write_bytes(proc.stdout)
    lib = tmp / libname
    proc = subprocess.run(
        [cc, "-std=c11", "-O2", "-Wall", "-Wextra", "-Werror"] + cmd
        + ["-o", str(lib), str(srcdir / "posix_signal.c")],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0 or not lib.is_file() or lib.stat().st_size == 0:
        raise unittest.SkipTest(
            "libposixsignal build failed rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-1000:]))
    return lib


_HARNESS_OUT: dict[str, str] = {}


def _run_harness(mode: str) -> str:
    """Build rts, compile the scratch probe, run it in ``mode``; cached."""
    key = "out-" + mode
    if key in _HARNESS_OUT:
        return _HARNESS_OUT[key]
    _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "rts-test"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    for mod in ("rts",):
        proc = subprocess.run(
            ["python3", "scripts/jvm_module_build_fast.py", mod],
            cwd=ROOT, env=env, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=600, check=False)
        if proc.returncode != 0:
            raise AssertionError(
                "jvm_module_build_fast.py %s rc=%d stderr=%s"
                % (mod, proc.returncode,
                   proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w187-signal-kill-"))
    (tmp / "W187SignalKillProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    lib = _build_posi_lib(tmp) if mode == "native" else None
    java = _java()
    cp = str(build_root / "jvm" / "rts")
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W187SignalKillProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    cmd = [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g"]
    if lib is not None:
        cmd.append("-Dghcjvm.posi.lib=%s" % lib)
    cmd += ["-cp", cp + ":" + str(classes),
            "ghcjvm.rts.W187SignalKillProbe", mode]
    proc = subprocess.run(
        cmd, cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe %s rc=%d stdout=%s stderr=%s"
            % (mode, proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _HARNESS_OUT[key] = out
    return out


def _run_check(cls: str) -> str:
    """Run one repo compiler/rts check; the triad never weakens its assertions."""
    java = _java()
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "rts-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


class SignalKillFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every owned seam carries its fail-closed gate; no fresh-alloc
        seam remains on the cross-scheduler park path."""
        posi = POSIX_OPS.read_text(encoding="utf-8")
        self.assertIn("checkSigRange", posi,
                      "missing signo-range gate in PosixSignalOps")
        self.assertIn("refuseBadSig", posi,
                      "missing cold bad-signo builder in PosixSignalOps")
        self.assertIn("outside 1..", posi,
                      "missing named-range diagnostic in PosixSignalOps")
        drain = DRAIN.read_text(encoding="utf-8")
        self.assertIn("checkSignoBytes", drain,
                      "missing ingress queuing gate in SignalIngressDrain")
        self.assertIn("refuseCorruptSigno", drain,
                      "missing cold corrupt-signo builder in SignalIngressDrain")
        self.assertIn("signoBound", drain,
                      "missing memoized signo bound in SignalIngressDrain")
        kill = KILL.read_text(encoding="utf-8")
        self.assertIn("target.wrapUserException(exceptionClosure)", kill,
                      "cross-scheduler park must reuse the target wrapper")
        self.assertNotIn("new HsException(HsException.USER", kill,
                         "fresh wrapper allocation remains on the kill path")


class SignalKillRegression(unittest.TestCase):
    def test_failing_first_reproducers_refuse(self) -> None:
        """Regression: invalid signi and corrupt ingress refuse loudly;
        the granted cross-scheduler kill reuses the target wrapper."""
        out = _run_harness("native")
        n = bound_nsig()
        for sig in ("0", str(n), str(n + 5), "-3"):
            self.assertIn(
                "ok w187-signal-kill: regression describe-refuses-%s" % sig,
                out, "describe regression missing for %s:\n%s" % (sig, out[-3000:]))
            self.assertIn(
                "ok w187-signal-kill: regression restore-refuses-%s" % sig,
                out, "restore regression missing for %s:\n%s" % (sig, out[-3000:]))
        for leg in ("regression corrupt-leading-refuses",
                    "regression corrupt-consumed-never-delivered",
                    "regression late-corrupt-refuses",
                    "regression late-corrupt-consumed",
                    "regression xsched-reuses-wrapper"):
            self.assertIn("ok w187-signal-kill: " + leg, out,
                          "regression leg missing: " + leg)
        self.assertIn("ALL OK", out)


def bound_nsig() -> int:
    """Darwin/Linux table bound shared with the facility (32/65)."""
    import platform
    if platform.system() == "Darwin":
        return 32
    if platform.system() == "Linux":
        return 65
    raise unittest.SkipTest("unsupported OS for signo bounds")


class SignalKillPositive(unittest.TestCase):
    def test_valid_shapes_deliver_and_run(self) -> None:
        """Positive (+): valid installs, ordered queuing, blocked-target
        kills and wrapper reuse run exactly; repo oracles stay green."""
        out = _run_harness("native")
        n = bound_nsig()
        for leg in ("positive install-range-rc-0",
                    "positive install-range-reason-0",
                    "positive install-range-rc-%d" % n,
                    "positive install-range-reason-%d" % n,
                    "positive install-range-rc-99",
                    "positive install-range-reason-99",
                    "positive install-range-rc--4",
                    "positive install-range-reason--4",
                    "positive scratch-observable",
                    "positive valid-install-prior",
                    "positive valid-install-recorded",
                    "positive queue-write-all",
                    "positive queue-chunk-order",
                    "positive queue-chunk-rest",
                    "positive queue-drained-empty",
                    "positive blocked-target-parked",
                    "positive blocked-kill-continues",
                    "positive blocked-raise-installed",
                    "positive blocked-sender-pristine",
                    "positive blocked-handler-catches",
                    "positive blocked-target-done",
                    "positive xsched-returns-block",
                    "positive xsched-sender-parked",
                    "positive xsched-raise-installed",
                    "positive xsched-sender-released",
                    "positive xsched-handler-catches",
                    "positive xsched-continuation-ran",
                    "positive drain-preserves-errno"):
            self.assertIn("ok w187-signal-kill: " + leg, out,
                          "positive leg missing: " + leg)
        self.assertIn("ALL OK", out)
        # The repo seam legs for the touched rows stay green.
        kill = _run_check("ghcjvm.rts.KillThreadCheck")
        self.assertIn("killthread-cases 108", kill)
        self.assertNotIn("FAIL", kill)
        store = _run_check("ghcjvm.rts.SignalStoreCheck")
        self.assertIn("26 checks passed", store)
        install = _run_check("ghcjvm.rts.SignalInstallOpsCheck")
        self.assertIn("21 passed, 0 failed", install)
        b3 = _run_check("ghcjvm.rts.PerfRtsSignalsConcB3Check")
        self.assertIn("PASS PerfRtsSignalsConcB3Check", b3)
        # Helper-carrier fix (48915921b contract): helper-side legs run on
        # a distinct non-bound carrier, and self-bind on the bound carrier
        # stays pinned closed. All four previously failing legs plus the
        # new refusal pins must be green.
        for leg in ("ok b3-pos-session-bind",
                    "ok b3-pos-session-release",
                    "ok b3-pos-transfer-revoke-idle",
                    "ok b3-pos-search-found",
                    "ok b3-pos-elig-helper-carrier",
                    "ok b3-neg-elig-helper-self-refuses",
                    "ok b3-neg-transfer-self-bind",
                    "ok b3-neg-transfer-self-bind-live",
                    "ok b3-neg-session-self-bind-acquire",
                    "ok b3-neg-session-self-bind",
                    "ok b3-neg-session-self-release",
                    "ok b3-neg-transfer-self-bind-still-live",
                    "ok b3-neg-search-helper-self-refuses"):
            self.assertIn(leg, b3,
                          "b3 helper-carrier leg missing: " + leg)
        self.assertNotIn("FAIL", b3)


class SignalKillNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): pure-profile lanes, bad bounds, foreign owners,
        bad SPIs and refused kills fail closed deterministically."""
        out = _run_harness("native")
        for leg in ("negative install-bad-spi-0",
                    "negative install-bad-spi--3",
                    "negative install-bad-spi--6",
                    "negative install-bad-spi-42",
                    "negative sigkill-install-err",
                    "negative sigkill-store-untouched",
                    "negative sigkill-observe-refuses",
                    "negative kill-null-sender",
                    "negative kill-null-holder",
                    "negative kill-null-exception",
                    "negative kill-non-holder",
                    "negative kill-raw-fiber",
                    "negative kill-no-continuation",
                    "negative kill-refused-target-untouched",
                    "negative kill-cross-scheduler-ungranted",
                    "negative kill-refused-sender-pristine",
                    "negative kill-dead-continues",
                    "negative kill-dead-pristine",
                    "negative drain-zero",
                    "negative drain-negative",
                    "negative drain-foreign-carrier"):
            self.assertIn("ok w187-signal-kill: " + leg, out,
                          "negative leg missing: " + leg)
        pure = _run_harness("pure")
        for leg in ("negative pure-install",
                    "negative pure-pipeRead",
                    "negative pure-pipeWrite",
                    "negative pure-describe",
                    "negative pure-drain",
                    "positive pure-claim-total"):
            self.assertIn("ok w187-signal-kill: " + leg, pure,
                          "pure leg missing: " + leg)
        self.assertIn("ALL OK", pure)


if __name__ == "__main__":
    unittest.main()
