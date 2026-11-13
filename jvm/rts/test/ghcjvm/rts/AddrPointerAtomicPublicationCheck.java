// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Typed-cell publication regressions for the pointer-cell-aware atomic
 * pointer CAS and exchange ({@code atomicCasAddrAddr#}, {@code
 * atomicExchangeAddrAddr#}).
 *
 * <p>Failing-first for the W5PTR repair: a successful {@code casAddr} /
 * {@code exchangeAddr} must publish the update's pointer cell atomically
 * with the raw RMW (typed readback observes the new target, the table
 * retains the new owner and releases the prior one), a failed CAS must
 * publish nothing, a null update must release the lane's record, and the
 * returned witness must keep the prior owner. Against the unrepaired
 * bytes every {@code *-rb-*} / {@code *-rel-*} / {@code new-own-*} /
 * {@code pure-*} / {@code interop-*} leg below fails (the raw word moves
 * but {@code pointerCells()} still names the prior target, so the
 * readback refuses stale); with the repair all legs pass.
 *
 * <p>Same package as the package-private F-A2 install and table APIs, so
 * retention is asserted on the table entries themselves (target identity),
 * not inferred from loads alone.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -Xverify:all -cp <rts-classes>:<this>
 * ghcjvm.rts.AddrPointerAtomicPublicationCheck}.
 */
public final class AddrPointerAtomicPublicationCheck {
  private static int checks;

  private AddrPointerAtomicPublicationCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static void refuses(String name, Runnable action, Class<? extends Throwable> type) {
    try {
      action.run();
      throw new AssertionError(name + " admitted");
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        throw new AssertionError(name, failure);
      }
      checks++;
    }
  }

  /** Write the raw word first, then release-publish the single-cell table (F-A2 order). */
  private static void install(NativeSegment src, long cell, NativeSegment target, long targetOff) {
    src.setLong(cell, target.baseAddress() + targetOff);
    Addr.installPointerCells(src, Map.of(cell, new Addr.PointerTarget(target, targetOff)));
  }

  private static boolean isNativeTo(Addr value, NativeSegment owner, long offset) {
    return value != null
        && value.profile() == Addr.Profile.NATIVE
        && value.owner == owner
        && value.token == offset;
  }

  private static void exchangeReadback() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr prior = AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0));
      check("xchg-rb-prior-keeps-old-owner", isNativeTo(prior, t0, 0));
      check("xchg-rb-raw-now-update", src.getLong(0) == t1.baseAddress());
      Addr back = base.readAddrOff(0);
      check("xchg-rb-typed-readback-new-target", isNativeTo(back, t1, 0));
      NativeSegment.PointerCellTable table = src.pointerCells();
      check("xchg-rb-table-retains-new-owner",
          table != null && table.cells().get(0L) != null && table.cells().get(0L).target() == t1);
    }
  }

  private static void casReadback() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, t0.addr(0), t1.addr(0));
      check("cas-rb-witness-keeps-old-owner", isNativeTo(witness, t0, 0));
      check("cas-rb-raw-now-update", src.getLong(0) == t1.baseAddress());
      check("cas-rb-typed-readback-new-target", isNativeTo(base.readAddrOff(0), t1, 0));
    }
    // Winning null-to-target CAS on an unregistered zero cell publishes too.
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, Addr.nullAddr(), t1.addr(0));
      check("cas-null-rb-witness-null",
          witness.profile() == Addr.Profile.PURE && witness.token == 0);
      check("cas-null-rb-typed-readback-new-target", isNativeTo(base.readAddrOff(0), t1, 0));
    }
  }

  private static void failedCasPublishesNothing() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8);
        NativeSegment t9 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, t9.addr(0), t1.addr(0));
      check("cas-loss-pub-witness-prior", isNativeTo(witness, t0, 0));
      check("cas-loss-pub-raw-unchanged", src.getLong(0) == t0.baseAddress());
      check("cas-loss-pub-readback-prior", isNativeTo(base.readAddrOff(0), t0, 0));
      NativeSegment.PointerCellTable table = src.pointerCells();
      check("cas-loss-pub-table-unchanged",
          table != null && table.cells().get(0L) != null && table.cells().get(0L).target() == t0);
    }
  }

  private static void nullReleases() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr prior = AddrPointerAtomicOps.exchangeAddr(base, Addr.nullAddr());
      check("null-rel-xchg-prior", isNativeTo(prior, t0, 0));
      check("null-rel-xchg-raw-zero", src.getLong(0) == 0L);
      check("null-rel-xchg-readback-null", base.readAddrOff(0).eq(Addr.nullAddr()));
      NativeSegment.PointerCellTable table = src.pointerCells();
      check("null-rel-xchg-record-released",
          table == null || !table.cells().containsKey(0L));
    }
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, t0.addr(0), Addr.nullAddr());
      check("null-rel-cas-witness-prior", isNativeTo(witness, t0, 0));
      check("null-rel-cas-raw-zero", src.getLong(0) == 0L);
      NativeSegment.PointerCellTable table = src.pointerCells();
      check("null-rel-cas-record-released",
          table == null || !table.cells().containsKey(0L));
      check("null-rel-cas-readback-null", base.readAddrOff(0).eq(Addr.nullAddr()));
    }
  }

  private static void priorOwnerReleasedFromTable() {
    // After a successful op the table no longer consults the prior owner:
    // closing it cannot break readback of the published update, while the
    // returned witness still names it.
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      NativeSegment t0 = new NativeSegment(8);
      try {
        install(src, 0, t0, 0);
        Addr base = src.addr(0);
        Addr prior = AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0));
        check("prior-rel-witness-names-old-owner", prior.owner == t0);
        t0.close();
        check("prior-rel-readback-survives-prior-close",
            isNativeTo(base.readAddrOff(0), t1, 0));
      } finally {
        t0.close();
      }
    }
  }

  private static void newOwnerRetained() {
    // The published record retains the update owner: closing it turns the
    // readback into an honest target-closed refusal (the load consults the
    // NEW owner, not the prior one).
    NativeSegment t1 = new NativeSegment(8);
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0));
      NativeSegment.PointerCellTable table = src.pointerCells();
      check("new-own-table-names-update",
          table != null && table.cells().get(0L) != null && table.cells().get(0L).target() == t1);
      check("new-own-readback-before-close", isNativeTo(base.readAddrOff(0), t1, 0));
      t1.close();
      refuses("new-own-close-breaks-readback", () -> base.readAddrOff(0),
          IllegalStateException.class);
    } finally {
      t1.close();
    }
  }

  private static void pureValueMirrorsStore() {
    // A pure-nonzero update stores its token raw and releases the lane's
    // record, exactly like the plain typed store: no ownership is
    // registered for a word no registration can name.
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr prior = AddrPointerAtomicOps.exchangeAddr(base, Addr.pure(0x1234L));
      check("pure-xchg-prior", isNativeTo(prior, t0, 0));
      check("pure-xchg-raw-token", src.getLong(0) == 0x1234L);
      NativeSegment.PointerCellTable table = src.pointerCells();
      check("pure-xchg-record-released",
          table == null || !table.cells().containsKey(0L));
      refuses("pure-xchg-readback-refuses", () -> base.readAddrOff(0),
          IllegalStateException.class);
    }
  }

  private static void typedStoreInterop() {
    // RMW ops serialize with plain typed stores on the source monitor:
    // alternating stores, CAS, and exchange keep raw word and table in
    // lockstep at every quiescent point.
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8);
        NativeSegment t2 = new NativeSegment(8);
        NativeSegment t3 = new NativeSegment(8)) {
      Addr base = src.addr(0);
      NativePointerStoreOps.writeAddrOff(base, 0, t1.addr(0));
      check("interop-store-readback", isNativeTo(base.readAddrOff(0), t1, 0));
      Addr witness = AddrPointerAtomicOps.casAddr(base, t1.addr(0), t2.addr(0));
      check("interop-cas-witness", isNativeTo(witness, t1, 0));
      check("interop-cas-readback", isNativeTo(base.readAddrOff(0), t2, 0));
      NativePointerStoreOps.writeAddrOff(base, 0, t3.addr(0));
      check("interop-store-after-cas", isNativeTo(base.readAddrOff(0), t3, 0));
      Addr prior = AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0));
      check("interop-xchg-prior", isNativeTo(prior, t3, 0));
      check("interop-xchg-readback", isNativeTo(base.readAddrOff(0), t1, 0));
    }
  }

  private static void concurrentCoherence() throws Exception {
    // Bounded smoke: writers alternate the cell between two registered
    // targets while readers load concurrently. Every decoded value is
    // exactly one of the two targets (never torn, never invented); racing
    // reads may honestly refuse stale (the same race a plain typed store
    // admits); the quiescent final state always decodes in agreement with
    // the raw word.
    final int writers = 2;
    final int readers = 2;
    final int iters = 500;
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8);
        NativeSegment t2 = new NativeSegment(8)) {
      install(src, 0, t1, 0);
      Addr base = src.addr(0);
      long w1 = t1.baseAddress();
      long w2 = t2.baseAddress();
      AtomicLong decoded = new AtomicLong();
      AtomicLong honestRefusal = new AtomicLong();
      AtomicLong bad = new AtomicLong();
      AtomicReference<Throwable> failure = new AtomicReference<>();
      Runnable writer =
          () -> {
            try {
              for (int i = 0; i < iters; i++) {
                Addr update = (i & 1) == 0 ? t1.addr(0) : t2.addr(0);
                Addr prior = AddrPointerAtomicOps.exchangeAddr(base, update);
                if (!isNativeTo(prior, t1, 0) && !isNativeTo(prior, t2, 0)) {
                  bad.incrementAndGet();
                }
              }
            } catch (Throwable t) {
              failure.compareAndSet(null, t);
            }
          };
      Runnable reader =
          () -> {
            try {
              for (int i = 0; i < iters; i++) {
                try {
                  Addr got = base.readAddrOff(0);
                  if (isNativeTo(got, t1, 0) || isNativeTo(got, t2, 0)) {
                    decoded.incrementAndGet();
                  } else {
                    bad.incrementAndGet();
                  }
                } catch (IllegalStateException honest) {
                  String message = honest.getMessage();
                  if (message != null
                      && (message.contains("stale or unregistered pointer word")
                          || message.contains("unregistered pointer cell"))) {
                    honestRefusal.incrementAndGet();
                  } else {
                    bad.incrementAndGet();
                  }
                }
              }
            } catch (Throwable t) {
              failure.compareAndSet(null, t);
            }
          };
      Thread[] threads = new Thread[writers + readers];
      for (int i = 0; i < writers; i++) {
        threads[i] = new Thread(writer, "pub-writer-" + i);
      }
      for (int i = 0; i < readers; i++) {
        threads[writers + i] = new Thread(reader, "pub-reader-" + i);
      }
      for (Thread thread : threads) {
        thread.start();
      }
      for (Thread thread : threads) {
        thread.join(60_000L);
      }
      for (Thread thread : threads) {
        check("conc-thread-terminated", !thread.isAlive());
      }
      if (failure.get() != null) {
        throw new AssertionError("conc-thread-failure", failure.get());
      }
      checks++;
      long reads = decoded.get() + honestRefusal.get();
      check("conc-reads-accounted", reads == (long) readers * iters);
      check("conc-no-torn", bad.get() == 0);
      // Quiescent final state: no writer in flight, so the table and the
      // raw word agree and the readback always decodes.
      long raw = src.getLong(0);
      check("conc-final-raw-known", raw == w1 || raw == w2);
      Addr fin = base.readAddrOff(0);
      check("conc-final-readback-agrees",
          (raw == w1 && isNativeTo(fin, t1, 0)) || (raw == w2 && isNativeTo(fin, t2, 0)));
    }
  }

  public static void main(String[] args) throws Exception {
    exchangeReadback();
    casReadback();
    failedCasPublishesNothing();
    nullReleases();
    priorOwnerReleasedFromTable();
    newOwnerRetained();
    pureValueMirrorsStore();
    typedStoreInterop();
    concurrentCoherence();
    System.out.println("addrpointeratomic-publication-checks " + checks);
  }
}
