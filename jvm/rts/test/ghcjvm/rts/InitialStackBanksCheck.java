// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Real -k/-ki scheduled explicit-stack initial reservation (INV-QUAL-007
 * triad).
 *
 * <p>Regression: scheduled fibers ignored {@code RtsFlags.initialStkBytes()}
 * and always started at 64 slots per lane, so a program run with e.g.
 * {@code +RTS -k8192 -RTS} got no initial reservation on the root, on a
 * fresh fork, on a pooled-bank fork, or on a recycled carrier shell.
 * Positive: every scheduled lane observes
 * {@code clamp(ceil(words/2), 64, stackLimit)} slots per lane (limit
 * always wins), the reservation is semantic ({@code reserve} inside it
 * grows nothing), absent/-kc/-kb keep the identical 64-slot default and
 * fast bank pool, and standalone public constructors are unchanged.
 * Negative: malformed size tokens refuse at parse with no state change,
 * and explicit bytes outside [8, 16777216] refuse while parsing
 * before any allocation is published.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all
 * --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.InitialStackBanksCheck}.
 */
public final class InitialStackBanksCheck {
  private InitialStackBanksCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static void eq(String name, long want, long got) {
    check(name, want == got, "want=" + want + " got=" + got);
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during initial-bank check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final Info BOOT_INFO =
      Info.blockWithFormal(new NeverCode(), 0, Abi.FUNCTION, "inibank-boot", 0, 1, 0, 0, 0);
  private static final Info BOX_INFO =
      Info.constructor("InitialStackBanksCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(String tag) {
    return new Con.R1(BOX_INFO, tag);
  }

  private static void parseFlag(String flag) {
    RtsFlags.resetForTest();
    RtsFlags.parse(List.of("+RTS", flag, "-RTS"));
  }

  private static int banksW(Fiber f) {
    return f.exportForClone().ws.length;
  }

  private static int banksR(Fiber f) {
    return f.exportForClone().rs.length;
  }

  private static void sized(String tag, Fiber f, int wantSlotsPerLane) {
    eq(tag + "-wslots", wantSlotsPerLane, banksW(f));
    eq(tag + "-rslots", wantSlotsPerLane, banksR(f));
    eq(tag + "-alloc-bytes", 2L * wantSlotsPerLane * 8L, f.allocatedStackBytes());
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.clear();
    }
  }

  /** Manual DONE publication mirroring the scheduler death arms (no dispatch). */
  private static void killForRecycle(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      f.state = FiberState.DONE;
    }
    f.releaseDoneStorage();
    s.ackThrowers(f, "dead");
    s.maybeRecycleCarrier(f);
  }

  private static boolean refusedAtParse(String flag) {
    RtsFlags.resetForTest();
    try {
      RtsFlags.parse(List.of("+RTS", flag, "-RTS"));
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED:")
          && RtsFlags.initialStkBytes() == 0;
    }
  }

  public static void main(String[] args) {
    // ---- regression: -k8192 => (8192/8)/2 = 512 slots per lane ----------
    parseFlag("-k8192");
    eq("reg-parse-bytes", 8192, RtsFlags.initialStkBytes());
    Scheduler rootSched = new Scheduler(1);
    try {
      Fiber root = rootSched.newRoot(0, Abi.DEFAULT_FUEL, 4096, false, BOOT_INFO, false);
      sized("reg-root", root, 512);
      // Semantic reserve: depth inside the reservation grows nothing.
      long before = root.allocatedStackBytes();
      check("reg-root-reserve-inside", root.reserve(400, 400), "reserve refused");
      eq("reg-root-reserve-no-growth", before, root.allocatedStackBytes());
      check("reg-root-unmounted-scratch", root.w.length == 0 && root.r.length == 0,
          "scheduled scratch changed");
    } finally {
      rootSched.shutdown();
    }

    // ---- positive: -ki lane, pooled factory (fast path factory) --------
    parseFlag("-ki2048");
    eq("pos-parse-ki-bytes", 2048, RtsFlags.initialStkBytes());
    Scheduler pooledSched = new Scheduler(1);
    try {
      Fiber pooled =
          Fiber.newPooledScheduledFiber(pooledSched, 0, Abi.DEFAULT_FUEL, 4096, false);
      sized("pos-pooled", pooled, 128);
    } finally {
      pooledSched.shutdown();
    }

    // ---- positive: fresh fork + recycled carrier shell -----------------
    parseFlag("-k8192");
    Scheduler forkSched = new Scheduler(1);
    forkSched.bindCarrier(0);
    try {
      Fiber parent = forkSched.newRoot(0, Abi.DEFAULT_FUEL, 4096, false, BOOT_INFO, false);
      check("pos-parent-dequeued", forkSched.takeNext(forkSched.caps.get(0)) == parent, "parent missing from run queue");
      Fiber child1 = forkSched.forkConfigured(parent, BOOT_INFO, box("inibank-1"), 0, false);
      sized("pos-fresh-fork", child1, 512);
      int pooledBefore = forkSched.caps.get(0).carrierPool.pooledCarriers();
      clearRunq(forkSched);
      killForRecycle(forkSched, child1);
      eq("reg-carrier-pooled", pooledBefore + 1,
          forkSched.caps.get(0).carrierPool.pooledCarriers());
      Fiber child2 = forkSched.forkConfigured(parent, BOOT_INFO, box("inibank-2"), 0, false);
      check("reg-carrier-recycled-same-shell", child2 == child1, "shell not recycled");
      sized("reg-recycled-fork", child2, 512);
    } finally {
      try {
        forkSched.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
      forkSched.shutdown();
    }

    // ---- positive: absent flag, -kc/-kb keep identical default ---------
    RtsFlags.resetForTest();
    RtsFlags.parse(List.of("+RTS", "-RTS"));
    eq("pos-absent-bytes", 0, RtsFlags.initialStkBytes());
    Fiber absent = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 4096, false);
    sized("pos-absent", absent, 64);
    parseFlag("-kc8192");
    sized("pos-kc-ignored", Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 4096, false), 64);
    parseFlag("-kb8192");
    sized("pos-kb-ignored", Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 4096, false), 64);

    // Standalone public constructors are unchanged by the flag.
    parseFlag("-k8192");
    sized("pos-standalone-default", new Fiber(Abi.DEFAULT_FUEL, 4096, false), 64);
    sized("pos-standalone-explicit",
        new Fiber(Abi.DEFAULT_FUEL, 4096, false, 300), 300);

    // ---- positive: limit always wins; 64-slot floor --------------------
    Fiber clamped = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 128, false);
    sized("pos-limit-clamp", clamped, 128);
    parseFlag("-k8");
    sized("pos-min-bytes-floor", Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 4096, false), 64);
    parseFlag("-k1032");
    sized("pos-odd-words", Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 4096, false), 65);
    parseFlag("-k1024");
    sized("pos-small-floor", Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 4096, false), 64);

    // ---- positive: no-flag fast pool still hits; sized leg skips it ----
    RtsFlags.resetForTest();
    RtsFlags.parse(List.of("+RTS", "-RTS"));
    Scheduler poolSched = new Scheduler(1);
    try {
      long[] pooledWs = new long[Fiber.INITIAL_BANK_SLOTS];
      Object[] pooledRs = new Object[Fiber.INITIAL_BANK_SLOTS];
      check("pos-pool-seeded",
          poolSched.caps.get(0).bankPool.release(pooledWs, pooledRs), "seed refused");
      parseFlag("-k8192");
      Fiber sizedPooled =
          Fiber.newPooledScheduledFiber(poolSched, 0, Abi.DEFAULT_FUEL, 4096, false);
      sized("pos-pool-sized-skips-64", sizedPooled, 512);
      check("pos-pool-sized-fresh-arrays",
          sizedPooled.exportForClone().ws != pooledWs
              && sizedPooled.exportForClone().rs != pooledRs,
          "sized leg consumed a 64-slot pooled pair");
      RtsFlags.resetForTest();
      RtsFlags.parse(List.of("+RTS", "-RTS"));
      Fiber fastPooled =
          Fiber.newPooledScheduledFiber(poolSched, 0, Abi.DEFAULT_FUEL, 4096, false);
      sized("pos-pool-fast-default", fastPooled, 64);
      check("pos-pool-fast-reuses-pair",
          fastPooled.exportForClone().ws == pooledWs
              && fastPooled.exportForClone().rs == pooledRs,
          "no-flag pooled leg missed the seeded pair");
    } finally {
      poolSched.shutdown();
    }

    // ---- negative: malformed tokens refuse at parse, no state change ---
    for (String bad : List.of("-kfoo", "-k", "-ki", "-k8x", "-k-8", "-k99999999999999999999")) {
      check("neg-parse-refused-" + bad, refusedAtParse(bad), "accepted or mutated state");
    }

    // ---- negative: explicit range [8, 16777216] enforced before creation ---
    for (String bad : List.of("-k1", "-k7", "-k16777217", "-k32m", "-ki1g")) {
      check("neg-range-refused-" + bad, refusedAtParse(bad), "accepted out-of-range initial size");
    }
    // Invalid scheduled state still refuses exactly as before.
    RtsFlags.resetForTest();
    boolean badState = false;
    try {
      Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 0, false);
    } catch (IllegalArgumentException e) {
      badState = true;
    }
    check("neg-limit-zero-refused", badState, "stackLimit 0 accepted");

    RtsFlags.resetForTest();
    System.out.println("initial-stack-banks-cases " + checks + " failures " + failures);
    if (failures > 0) {
      System.exit(1);
    }
  }
}
