// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * W308 triad check (INV-HEAP-002/003, weak001/stableptr*): finalizeWeak#
 * idempotence and post-finalization deRefWeak# dead report through
 * {@link Weak}; StablePtrOps double-free/zero/out-of-bounds guards;
 * StaticPtrOps fingerprint lookup/registration (first registration wins
 * across both backing tables); WeakFamily drain-state reset on clear;
 * WeakResume label discipline; WeakSnapshotTaker supply; HostRef leaf.
 *
 * <p>Regression legs (fail pre-fix): {@code reg-spt-duplicate-bridge}
 * (a duplicate Con insert bridged into the MallocOps table and shadowed
 * the first registration on the foreign lookup leg),
 * {@code reg-weakfamily-clear-draining} ({@code clear()} left
 * {@code draining} set so no later drain could begin), and
 * {@code reg-weakresume-bad-label} (labels other than CREATE/ATTACH
 * silently resumed as ATTACH). Positive legs pin the valid shapes;
 * negative legs pin fail-closed refusals.
 */
public final class WeakStaticStableW308Check {
  private WeakStaticStableW308Check() {}

  static int failures;

  static void check(String name, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " :: " + detail);
    if (!ok) {
      failures++;
    }
  }

  static boolean throwsIse(Runnable r) {
    try {
      r.run();
      return false;
    } catch (IllegalStateException | IllegalArgumentException e) {
      return true;
    }
  }

  static final Info W308_INFO =
      Info.constructor("W308Check.Box", 1, new byte[] {Abi.REP_WORD});

  static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  static Addr keyAddr(long w0, long w1, List<Object> keep) {
    NativeSegment seg = new NativeSegment(16);
    seg.setLong(0, w0);
    seg.setLong(8, w1);
    keep.add(seg);
    return Addr.nativeAddr(seg, 0);
  }

  public static void main(String[] args) throws Exception {
    System.clearProperty("ghcjvm.allowUserFfi");
    List<Object> keep = new ArrayList<>();
    // ---- regression: SPT duplicate insert must not bridge/shadow ----
    {
      long w0 = 0x573330380001L;
      long w1 = 0x573330380002L;
      Object first = new Object();
      Con second = new Con.W1(W308_INFO, 7L);
      check("reg-spt-first-insert", StablePtrOps.hsSptInsert(w0, w1, first) == first, "");
      Object dup = StablePtrOps.hsSptInsert(w0, w1, second);
      check("reg-spt-duplicate-prior", dup == first, dup);
      check("reg-spt-table-first", StablePtrOps.hsSptLookup(w0, w1) == first, "");
      boolean refused = throwsIse(() -> StaticPtrOps.hsSptLookup(keyAddr(w0, w1, keep)));
      check("reg-spt-duplicate-bridge", refused,
          "foreign lookup must name the first (non-closure) referent and refuse, not the duplicate Con");
    }
    // ---- regression: WeakFamily.clear resets drain state ----
    {
      WeakFamily wf = new WeakFamily();
      boolean began = wf.beginDrain();
      wf.clear();
      boolean rebegan = wf.beginDrain();
      check("reg-weakfamily-clear-draining", began && rebegan,
          "began=" + began + " rebegan=" + rebegan);
      wf.endDrain();
      check("pos-weakfamily-cycle", wf.beginDrain() && wf.pollRunnable() == null, "");
      wf.endDrain();
    }
    // ---- regression: WeakResume labels ----
    {
      Fiber f = freshFiber();
      boolean badInfo = throwsIse(() -> ((WeakResume) WeakResume.CREATE.code).info(2));
      boolean badRun = throwsIse(() -> ((WeakResume) WeakResume.CREATE.code).run(7, f));
      check("reg-weakresume-bad-label", badInfo && badRun, "info2=" + badInfo + " run7=" + badRun);
      check("pos-weakresume-labels",
          ((WeakResume) WeakResume.CREATE.code).run(0, f) == Abi.RETURN
              && ((WeakResume) WeakResume.CREATE.code).run(1, f) == Abi.RETURN
              && ((WeakResume) WeakResume.CREATE.code).info(0) == WeakResume.CREATE
              && ((WeakResume) WeakResume.CREATE.code).info(1) == WeakResume.ATTACH,
          "");
    }
    // ---- positive/negative: finalizeWeak# idempotence (weak001 shape) ----
    {
      Weak.resetForTest();
      Fiber f = freshFiber();
      Object key = new Con.W1(W308_INFO, 1L);
      Object value = new Con.W1(W308_INFO, 2L);
      int mk = Weak.mkNoFinalizer(f, key, value);
      Object weakObj = f.r[0];
      int live = Weak.deRef(f, weakObj);
      check("pos-weak-live-deref", mk == Abi.RETURN && live == Abi.RETURN
          && f.w[0] == 1 && f.r[0] == value, "mk=" + mk + " w0=" + f.w[0]);
      int fin1 = Weak.finalizeExplicit(f, weakObj);
      long wFirst = f.w[0];
      Object rFirst = f.r[0];
      int fin2 = Weak.finalizeExplicit(f, weakObj);
      check("pos-finalize-idempotent", fin1 == Abi.RETURN && fin2 == Abi.RETURN
          && wFirst == 0 && rFirst == Weak.DUMMY && f.w[0] == 0 && f.r[0] == Weak.DUMMY,
          "w1=" + wFirst + " w2=" + f.w[0]);
      int dead = Weak.deRef(f, weakObj);
      check("pos-deref-after-finalize-dead", dead == Abi.RETURN
          && f.w[0] == 0 && f.r[0] == Weak.DUMMY, "w0=" + f.w[0]);
      check("neg-finalize-nonweak", Weak.finalizeExplicit(f, value) == Abi.FAULT, "");
      Weak.resetForTest();
    }
    // ---- positive/negative: StablePtrOps guards ----
    {
      Object payload = new Con.W1(W308_INFO, 3L);
      Object carrier = StablePtrOps.make(payload);
      Object other = StablePtrOps.make(payload);
      check("pos-stable-deref-equal", StablePtrOps.deRef(carrier) == payload
          && StablePtrOps.equal(carrier, carrier) == 1L
          && StablePtrOps.equal(carrier, other) == 0L, "");
      StablePtrOps.free(carrier);
      check("neg-stable-double-free", throwsIse(() -> StablePtrOps.free(carrier)), "");
      check("neg-stable-deref-freed", throwsIse(() -> StablePtrOps.deRef(carrier)), "");
      check("neg-stable-zero-handle", throwsIse(() -> StablePtrOps.deRef(0L)), "");
      check("neg-stable-oob-handle", throwsIse(() -> StablePtrOps.deRef(-1L))
          && throwsIse(() -> StablePtrOps.deRef(Long.MAX_VALUE)), "");
      check("neg-stable-nulls", throwsIse(() -> StablePtrOps.make(null))
          && throwsIse(() -> StablePtrOps.free(null))
          && throwsIse(() -> StablePtrOps.equal(null, other)), "");
      StablePtrOps.free(other);
    }
    // ---- positive: StaticPtrOps fingerprint lookup/count ----
    {
      long w0 = 0x573330380003L;
      long w1 = 0x573330380004L;
      Con referent = new Con.W1(W308_INFO, 9L);
      int before = StaticPtrOps.hsSptKeyCount();
      StablePtrOps.hsSptInsert(w0, w1, referent);
      Addr hit = StaticPtrOps.hsSptLookup(keyAddr(w0, w1, keep));
      check("pos-spt-lookup-hit", HeapAddrOps.toValue(hit) == referent, hit);
      check("pos-spt-key-count", StaticPtrOps.hsSptKeyCount() == before + 1,
          before + "->" + StaticPtrOps.hsSptKeyCount());
      Addr miss = StaticPtrOps.hsSptLookup(keyAddr(0x573330380005L, 6L, keep));
      check("pos-spt-lookup-miss-null", miss.profile() == Addr.Profile.PURE
          && miss.token == 0, miss);
      check("pos-spt-null-key", StaticPtrOps.hsSptLookup(null).token == 0, "");
    }
    // ---- positive/negative: snapshot taker + HostRef ----
    {
      Scheduler s = new Scheduler(1);
      s.attachProgram(new Linker(Map.of()));
      s.bindCarrier(0);
      try {
        check("pos-snapshot-take", WeakSnapshotTaker.take(s) != null, "");
      } finally {
        s.unbindCarrier(0);
      }
      check("neg-snapshot-null", throwsIse(() -> {
        try {
          WeakSnapshotTaker.take(null);
        } catch (RootSnapshot.SnapshotFailedException e) {
          throw new IllegalStateException(e);
        }
      }), "");
      Object marker = new Object();
      check("pos-hostref-leaf", new HostRef(marker).target == marker
          && !HostRef.isSemanticHaskellRoot(), "");
      boolean npe = false;
      try {
        new HostRef(null);
      } catch (NullPointerException e) {
        npe = true;
      }
      check("neg-hostref-null", npe, "");
    }
    if (failures != 0) {
      System.out.println("w308-check FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w308-check PASS");
  }
}
