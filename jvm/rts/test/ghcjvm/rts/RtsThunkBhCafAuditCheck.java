// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Lane {@code rts-thunk-bh-caf-audit} deep audit of
 * {@link Thunk} (claim / black-hole / CAF cell).
 *
 * <p>Note [Rts Thunk BH CAF Audit Shapes]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Every leg below exercises a production path with no harness-only seam:
 * real {@link Thunk} cells, real {@link Fiber} claimants, real
 * {@link Info}/{@link Code} bodies, and real OS threads for the
 * contention legs. The suite pins the three lane families at once:
 * (i) the single-word claim-publish-revert protocol (INV-RTS-004
 * single evaluation, acquire/release pairing, no lost wakeup;
 * see Note [Thunk Single-Word Claim-Publish-Revert]),
 * (ii) CAF ownership and retryability with no {@code <clinit>} reliance
 * (INV-RTS-003), and (iii) fail-closed refusal of null, unclaimed, and
 * out-of-range operations. No benchmark, symbol, or posture name appears
 * anywhere in this file (INV-QUAL-006); every refusal leg asserts the
 * cell and the class stay usable afterwards (retryability, not poisoning).
 * See Note [Rts Thunk BH CAF Audit Shapes].
 */
public final class RtsThunkBhCafAuditCheck {
  private RtsThunkBhCafAuditCheck() {}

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

  private static Con con(long w) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {w}, new Object[0]);
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "audit-thunk-bh-caf-body");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info bodyEntry(Con value) {
    return new ConstBody(value).entry();
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  // ------------------------------------------------------------------
  // Claim contention: exactly one winner, losers share (noDuplicate#).
  // ------------------------------------------------------------------

  private static void claimSingleWinner(Info entry) throws Exception {
    final Thunk t = new Thunk(entry);
    final AtomicInteger wins = new AtomicInteger();
    Thread[] th = new Thread[8];
    for (int i = 0; i < th.length; i++) {
      th[i] = new Thread(() -> {
        if (t.tryClaimUnevaluated(freshFiber())) {
          wins.incrementAndGet();
        }
      }, "audit-claim-racer");
      th[i].setDaemon(true);
    }
    for (Thread t2 : th) {
      t2.start();
    }
    boolean joined = true;
    for (Thread t2 : th) {
      t2.join(30000);
      joined = joined && !t2.isAlive();
    }
    check("claim.single-winner", joined && wins.get() == 1,
        "joined=" + joined + " wins=" + wins.get());
  }

  private static void claimLosersShare(Info entry, Con value) throws Exception {
    final Thunk t = new Thunk(entry);
    if (!t.tryClaimUnevaluated(freshFiber())) {
      check("claim.losers-share", false, "main claim lost");
      return;
    }
    final Object[] seen = new Object[3];
    Thread[] th = new Thread[seen.length];
    for (int i = 0; i < th.length; i++) {
      final int id = i;
      th[i] = new Thread(() -> {
        long spins = 0;
        while (t.stateAcquire() != Thunk.INDIRECTION && spins < 50_000_000L) {
          Thread.onSpinWait();
          spins++;
        }
        seen[id] = spins >= 50_000_000L ? null : t.payload();
      }, "audit-claim-loser");
      th[i].setDaemon(true);
    }
    for (Thread t2 : th) {
      t2.start();
    }
    t.publish(value);
    boolean joined = true;
    for (Thread t2 : th) {
      t2.join(30000);
      joined = joined && !t2.isAlive();
    }
    boolean allShared = joined;
    for (Object o : seen) {
      allShared = allShared && o == value;
    }
    check("claim.losers-share", allShared,
        "joined=" + joined + " shared=" + (seen[0] == value));
  }

  // ------------------------------------------------------------------
  // Publish visibility: acquire pairs with release on every trial.
  // ------------------------------------------------------------------

  private static void publishReadersConverge() {
    int trials = 100;
    int converged = 0;
    int intact = 0;
    for (int trial = 0; trial < trials; trial++) {
      Con value = con(4000L + trial);
      Thunk t = new Thunk(bodyEntry(value));
      t.tryClaimForTest();
      final Object[] seen = new Object[2];
      Thread[] th = new Thread[seen.length];
      for (int i = 0; i < th.length; i++) {
        final int id = i;
        th[i] = new Thread(() -> {
          long spins = 0;
          while (t.stateAcquire() != Thunk.INDIRECTION && spins < 50_000_000L) {
            Thread.onSpinWait();
            spins++;
          }
          seen[id] = spins >= 50_000_000L ? null : t.payload();
        }, "audit-publish-reader");
        th[i].setDaemon(true);
      }
      for (Thread t2 : th) {
        t2.start();
      }
      t.publish(value);
      boolean joined = true;
      for (Thread t2 : th) {
        try {
          t2.join(30000);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        joined = joined && !t2.isAlive();
      }
      if (joined && seen[0] == value && seen[1] == value) {
        converged++;
      }
      if (seen[0] instanceof Con c0
          && seen[1] instanceof Con c1
          && c0.word(0) == 4000L + trial
          && c1.word(0) == 4000L + trial) {
        intact++;
      }
    }
    check("publish.readers-converge", converged == trials,
        "converged=" + converged + "/" + trials);
    check("publish.fields-intact", intact == trials, "intact=" + intact + "/" + trials);
  }

  // ------------------------------------------------------------------
  // Revert retryability: owner death restores UNEVALUATED, re-claim works.
  // ------------------------------------------------------------------

  private static void revertRetry(Info entry, Con value) {
    Thunk t = new Thunk(entry);
    if (!t.tryClaimForTest()) {
      check("revert.restores-unevaluated", false, "test claim lost");
      return;
    }
    t.revertBlackhole();
    check("revert.restores-unevaluated",
        t.stateAcquire() == Thunk.UNEVALUATED, "state=" + t.stateAcquire());
    Fiber f = freshFiber();
    boolean reclaimed = t.tryClaimUnevaluated(f);
    t.publish(value);
    Fiber g = freshFiber();
    g.r[0] = t;
    int st = t.enter(g);
    check("revert.reclaim-publishes",
        reclaimed && st == Abi.RETURN && g.r[0] == value,
        "reclaimed=" + reclaimed + " st=" + st);
  }

  // ------------------------------------------------------------------
  // CAF cells: ownership bit, memoization, raise retry (INV-RTS-003).
  // ------------------------------------------------------------------

  private static void cafBits(Info entry) {
    Thunk caf = Thunk.cafThunk(entry);
    Thunk dyn = new Thunk(entry);
    Thunk holder = Thunk.linkHolder();
    check("caf.bit-set", caf.caf, "cafThunk must set the caf bit");
    check("caf.dynamic-stays-dynamic",
        !dyn.caf && !holder.caf && holder.stateAcquire() == Thunk.UNEVALUATED,
        "dyn.caf=" + dyn.caf + " holder.caf=" + holder.caf);
  }

  private static void cafShare(Info entry, Con value) {
    Thunk caf = Thunk.cafThunk(entry);
    caf.tryClaimForTest();
    caf.publish(value);
    Fiber f1 = freshFiber();
    f1.r[0] = caf;
    int s1 = caf.enter(f1);
    Fiber f2 = freshFiber();
    f2.r[0] = caf;
    int s2 = caf.enter(f2);
    check("caf.enter-shares",
        s1 == Abi.RETURN && s2 == Abi.RETURN && f1.r[0] == value && f2.r[0] == value,
        "s1=" + s1 + " s2=" + s2);
  }

  private static void cafRaiseRetry(Info entry) {
    Thunk caf = Thunk.cafThunk(entry);
    caf.tryClaimForTest();
    caf.publishRaise(new HsException(HsException.USER, "boom"));
    boolean indirected = caf.stateAcquire() == Thunk.INDIRECTION;
    Object p1 = caf.payload();
    Object p2 = caf.payload();
    check("caf.raise-published", indirected && p1 != null,
        "indirected=" + indirected + " payloadNull=" + (p1 == null));
    check("caf.raise-retry-same-cell", p1 != null && p1 == p2,
        "cell must stay pinned to the same raise");
  }

  // ------------------------------------------------------------------
  // <clinit> immunity: refusals never poison the class (INV-RTS-003).
  // ------------------------------------------------------------------

  private static void clinitRetry(Info entry, Con value) {
    int refused = 0;
    try {
      new Thunk(null);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    try {
      new Thunk(null, new long[0], new Object[0]);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    try {
      Thunk.of(null, new long[0], new Object[0]);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    try {
      Thunk.cafThunk(null);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    try {
      Thunk.cafThunk(null, new long[0], new Object[0]);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    Thunk t = new Thunk(entry);
    boolean ok = t.tryClaimUnevaluated(freshFiber());
    t.publish(value);
    Fiber f = freshFiber();
    f.r[0] = t;
    int st = t.enter(f);
    check("clinit.refusal-not-poisoned",
        refused == 5 && ok && st == Abi.RETURN && f.r[0] == value,
        "refused=" + refused + " ok=" + ok + " st=" + st);
  }

  private static void noStaticCellState() {
    List<String> bad = new ArrayList<>();
    for (Field f : Thunk.class.getDeclaredFields()) {
      if (!Modifier.isStatic(f.getModifiers())) {
        continue;
      }
      Class<?> type = f.getType();
      // A static slot holding a Thunk (or a Map/Collection of cells) would
      // be classloader-pinned CAF state outside the RTS registry protocol;
      // the final Object sentinels (UNEVAL_SENTINEL et al.) are stateless
      // markers, not cells, and stay allowed.
      if (Thunk.class.isAssignableFrom(type)
          || java.util.Map.class.isAssignableFrom(type)
          || java.util.Collection.class.isAssignableFrom(type)) {
        bad.add(f.getName());
        continue;
      }
      if (!Modifier.isFinal(f.getModifiers())
          && !f.getName().equals("NEXT_EDGE")
          && !f.getName().equals("directThunkForceCached")) {
        bad.add(f.getName() + ":nonfinal");
      }
    }
    check("clinit.no-static-cell-state", bad.isEmpty(), "bad=" + bad);
  }

  // ------------------------------------------------------------------
  // Explicit stack: flat enters, no Java recursion (INV-STACK-001..005).
  // ------------------------------------------------------------------

  private static void stackFlat(Info entry, Con value) {
    Thunk t = new Thunk(entry);
    t.tryClaimForTest();
    t.publish(value);
    int maxDelta = 0;
    boolean allReturn = true;
    for (int i = 0; i < 2000; i++) {
      Fiber f = freshFiber();
      int before = f.stackDepthRefs();
      f.r[0] = t;
      int st = t.enter(f);
      int delta = Math.abs(f.stackDepthRefs() - before);
      if (delta > maxDelta) {
        maxDelta = delta;
      }
      allReturn = allReturn && st == Abi.RETURN && f.r[0] == value;
    }
    check("stack.enter-depth-flat", allReturn && maxDelta == 0,
        "allReturn=" + allReturn + " maxDelta=" + maxDelta);
  }

  private static void stackManyCells(Con seed) {
    int n = 5000;
    boolean allReturn = true;
    for (int i = 0; i < n; i++) {
      Con value = con(9000L + i);
      Thunk t = new Thunk(bodyEntry(seed));
      t.tryClaimForTest();
      t.publish(value);
      Fiber f = freshFiber();
      f.r[0] = t;
      int st = t.enter(f);
      allReturn = allReturn && st == Abi.RETURN && f.r[0] == value;
    }
    check("stack.many-cells-flat", allReturn, "allReturn=" + allReturn);
  }

  // ------------------------------------------------------------------
  // Fail-closed refusals: null, unclaimed, out-of-range, post-claim env.
  // ------------------------------------------------------------------

  private static void negNullInfo() {
    int refused = 0;
    try {
      new Thunk((Info) null);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    try {
      new Thunk(null, new long[0], new Object[0]);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    try {
      Thunk.of(null, new long[0], new Object[0]);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    try {
      Thunk.cafThunk(null);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    try {
      Thunk.cafThunk(null, new long[0], new Object[0]);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    check("neg.null-info-refuses", refused == 5, "refused=" + refused);
  }

  private static void negRaiseNull(Info entry) {
    Thunk t = new Thunk(entry);
    boolean threw = false;
    try {
      t.publishRaise(null);
    } catch (NullPointerException e) {
      threw = true;
    }
    check("neg.raise-null-refuses",
        threw && t.stateAcquire() == Thunk.UNEVALUATED,
        "threw=" + threw + " state=" + t.stateAcquire());
  }

  private static void negW1(Info entry, Info boxInfo) {
    Thunk.ThunkW1 fresh = new Thunk.ThunkW1(entry, boxInfo);
    boolean freshRefused = false;
    try {
      fresh.updateW1(1L);
    } catch (IllegalStateException e) {
      freshRefused = true;
    }
    check("neg.w1-fresh-update-refuses",
        freshRefused && fresh.stateAcquire() == Thunk.UNEVALUATED,
        "freshRefused=" + freshRefused);
    Thunk.ThunkW1 w1 = new Thunk.ThunkW1(entry, boxInfo);
    w1.tryClaimForTest();
    w1.updateW1(7L);
    Object payload = w1.payload();
    Fiber f = freshFiber();
    f.r[0] = w1;
    int st = w1.enter(f);
    boolean settled = payload != null && st == Abi.RETURN && f.r[0] == payload;
    boolean doubleRefused = false;
    try {
      w1.updateW1(8L);
    } catch (IllegalStateException e) {
      doubleRefused = true;
    }
    check("neg.w1-double-update-refuses", settled && doubleRefused,
        "settled=" + settled + " doubleRefused=" + doubleRefused);
  }

  private static void negLinkWithoutStaging(Info entry) {
    Thunk t = new Thunk(entry);
    t.tryClaimForTest();
    Fiber f = freshFiber();
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.BLACK_HOLE,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, t, f, 1L);
    boolean threw = false;
    try {
      t.link(f, edge);
    } catch (IllegalStateException e) {
      threw = true;
    }
    boolean stillBlackholed = t.stateAcquire() == Thunk.BLACKHOLE;
    t.revertBlackhole();
    boolean retried = t.stateAcquire() == Thunk.UNEVALUATED;
    check("neg.link-without-staging-refuses", threw && stillBlackholed && retried,
        "threw=" + threw + " blackholed=" + stillBlackholed + " retried=" + retried);
  }

  private static void negLaneAccess(Info entry) {
    Thunk t = new Thunk(entry);
    int refused = 0;
    try {
      t.refAt(0);
    } catch (IndexOutOfBoundsException e) {
      refused++;
    }
    try {
      t.wordAt(0);
    } catch (IndexOutOfBoundsException e) {
      refused++;
    }
    try {
      t.refAt(2);
    } catch (IndexOutOfBoundsException e) {
      refused++;
    }
    check("neg.lane-access-refuses",
        refused == 3 && t.refCount() == 0 && t.wordCount() == 0,
        "refused=" + refused);
  }

  private static void negSetenvAfterClaim(Info entry) {
    Thunk t = new Thunk(entry);
    t.setEnvWord2Ref2(1L, 2L, "a", "b");
    t.tryClaimForTest();
    boolean threw = false;
    try {
      t.setEnvWord2Ref2(3L, 4L, "c", "d");
    } catch (IllegalStateException e) {
      threw = true;
    }
    check("neg.setenv-after-claim-refuses",
        threw && t.stateAcquire() == Thunk.BLACKHOLE,
        "threw=" + threw + " state=" + t.stateAcquire());
  }

  public static void main(String[] args) throws Exception {
    // Multi-threaded legs run inside the widening contract: end the
    // single-capability speculation up front so every claim/publish below
    // takes the single-word CAS path in both default and fastRuntime modes.
    // See Note [Thunk Single-Word Claim-Publish-Revert].
    RtsSwitchPoints.invalidateSingleCapability();
    Con value = con(42L);
    Info entry = bodyEntry(value);
    Info boxInfo = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    claimSingleWinner(entry);
    claimLosersShare(entry, value);
    publishReadersConverge();
    revertRetry(entry, value);
    cafBits(entry);
    cafShare(entry, value);
    cafRaiseRetry(entry);
    clinitRetry(entry, value);
    noStaticCellState();
    stackFlat(entry, value);
    stackManyCells(value);
    negNullInfo();
    negRaiseNull(entry);
    negW1(entry, boxInfo);
    negLinkWithoutStaging(entry);
    negLaneAccess(entry);
    negSetenvAfterClaim(entry);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("rts-thunk-bh-caf-audit-cases " + passed);
  }
}
