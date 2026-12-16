// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;
import java.lang.reflect.Field;
import java.util.concurrent.atomic.AtomicLong;

/**
 * W304 triad check ({@code StableTable}/{@code StablePtrOps}/{@code Bco}/
 * {@code BcoOps}): StablePtr strong-root lifecycle with free/ABA refusal,
 * StableName weak identity with GC clearing and mint ownership, id-space
 * exhaustion refusal, and {@code newBCO#}/{@code mkApUpd0#} parity legs
 * (bitmap copy, bounds and ptr-unlink drift refusals at wrap and entry).
 * See Note [W304 StableName weak identity and mint ownership] in
 * {@link StableTable}. Prints one deterministic summary line.
 */
public final class StableBcoW304Check {
  private StableBcoW304Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " :: " + detail);
    if (ok) {
      checks++;
    } else {
      failures++;
    }
  }

  private static boolean refuses(Runnable r, String needle) {
    try {
      r.run();
      return false;
    } catch (IllegalStateException | IllegalArgumentException e) {
      return e.getMessage() != null && e.getMessage().contains(needle);
    }
  }

  private static Con box(String s) {
    Info info = Info.constructor("W304.Box", 1, new byte[] {Abi.REP_REF});
    return new Con.R1(info, s);
  }

  private static boolean awaitClear(WeakReference<?> ref) throws Exception {
    for (int i = 0; i < 100 && ref.get() != null; i++) {
      System.gc();
      Thread.sleep(10);
    }
    return ref.get() == null;
  }

  /** Weak handle to the most recent doomed referent (see makeDoomedName). */
  private static final java.util.concurrent.atomic.AtomicReference<WeakReference<Object>>
      DOOMED_REF = new java.util.concurrent.atomic.AtomicReference<>();

  private static Object makeDoomedName() {
    Con temp = box("w304-doomed");
    DOOMED_REF.set(new WeakReference<>(temp));
    return StableTable.makeStableName(temp);
  }

  private static WeakReference<Object> makeFreedPtrReferent() {
    Con temp = box("w304-freed");
    WeakReference<Object> ref = new WeakReference<>(temp);
    Object carrier = StablePtrOps.make(temp);
    StablePtrOps.free(carrier);
    return ref;
  }

  private static void stablePtrLegs() throws Exception {
    Object payload = box("w304-live");
    Object carrier = StablePtrOps.make(payload);
    Object sibling = StablePtrOps.make(payload);
    check("pos-ptr-deref-identity", StablePtrOps.deRef(carrier) == payload, "payload mismatch");
    check("pos-ptr-eq-self", StablePtrOps.equal(carrier, carrier) == 1L, "eq self");
    check("pos-ptr-eq-distinct-carrier", StablePtrOps.equal(carrier, sibling) == 0L, "eq sibling");
    WeakReference<Object> liveRef = new WeakReference<>(payload);
    System.gc();
    check("pos-ptr-strong-root", liveRef.get() == payload, "referent collected while ptr live");
    StablePtrOps.free(carrier);
    check("neg-ptr-deref-after-free-refuses",
        refuses(() -> StablePtrOps.deRef(carrier), "stale"), "deRef after free");
    check("neg-ptr-double-free-refuses",
        refuses(() -> StablePtrOps.free(carrier), "stale"), "double free");
    check("neg-ptr-eq-after-free-refuses",
        refuses(() -> StablePtrOps.equal(carrier, carrier), "REFUSED"), "eq after free");
    StableTable.StablePtr forged = new StableTable.StablePtr(424242L, payload, null);
    check("neg-ptr-forged-carrier-refuses",
        refuses(() -> StablePtrOps.deRef(forged), "REFUSED"), "forged carrier");
    check("neg-ptr-make-null-refuses",
        refuses(() -> StablePtrOps.make(null), "REFUSED"), "make null");
    StablePtrOps.free(sibling);
    WeakReference<Object> freedRef = makeFreedPtrReferent();
    check("pos-ptr-referent-released-after-free", awaitClear(freedRef), "still held after free");
  }

  private static void stableNameLegs() throws Exception {
    Object target = box("w304-target");
    Object other = box("w304-other");
    Object n1 = StableTable.makeStableName(target);
    Object n2 = StableTable.makeStableName(target);
    Object n3 = StableTable.makeStableName(other);
    check("pos-name-same-referent-same-entry", n1 == n2 && n1.equals(n2), "hash-cons");
    check("pos-name-same-id", StableTable.stableNameToInt(n1) == StableTable.stableNameToInt(n2),
        "ids differ");
    check("pos-name-hash-identity", n1.hashCode() == System.identityHashCode(target), "hash");
    check("pos-name-distinct-referents-distinct",
        !n1.equals(n3) && StableTable.stableNameToInt(n1) != StableTable.stableNameToInt(n3),
        "distinct");
    // Indirection chase: a settled thunk names its payload's entry.
    Thunk t = new Thunk(Info.thunk(new Code() {
      @Override public int run(int label, Fiber f) { return f.fault("w304 body entered"); }
      @Override public Info info(int label) { return null; }
    }, 0, "w304-thunk"));
    t.publish(target);
    check("pos-name-indirection-chase", StableTable.makeStableName(t) == n1, "chase");
    check("neg-name-null-refuses",
        refuses(() -> StableTable.makeStableName(null), "REFUSED"), "null referent");
    check("neg-name-toint-nonname-refuses",
        refuses(() -> StableTable.stableNameToInt(new Object()), "REFUSED"), "non-name");
    check("neg-name-toint-null-refuses",
        refuses(() -> StableTable.stableNameToInt(null), "REFUSED"), "null name");
    // Regression: forged and foreign-table carriers must not be honoured.
    check("reg-name-forged-mint-refuses",
        refuses(() -> new StableTable.StableName(StableTable.RUNTIME, 999L, target, new Object()),
            "REFUSED"),
        "forged mint accepted");
    Object foreign = new StableTable().mkName(target);
    check("reg-name-foreign-table-toint-refuses",
        refuses(() -> StableTable.stableNameToInt(foreign), "REFUSED"), "foreign toInt");
    check("reg-name-foreign-not-equal", !foreign.equals(n1) && !n1.equals(foreign), "foreign eq");
    check("liveRef-target-kept", target != null && other != null, "roots");
  }

  private static void stableNameGcLegs() throws Exception {
    int before = StableTable.RUNTIME.stableNameCount();
    Object name = makeDoomedName();
    WeakReference<Object> ref = DOOMED_REF.get();
    long id = StableTable.stableNameToInt(name);
    int hash = name.hashCode();
    int created = StableTable.RUNTIME.stableNameCount();
    check("reg-name-entry-created", created >= before + 1, "count=" + created);
    boolean cleared = awaitClear(ref);
    check("reg-name-referent-collected-while-named", cleared, "strongly retained");
    int after = created;
    for (int i = 0; i < 100 && after >= created; i++) {
      after = StableTable.RUNTIME.stableNameCount();
      if (after >= created) {
        Thread.sleep(10);
      }
    }
    check("reg-name-entry-expunged", after < created, "count " + created + " -> " + after);
    check("pos-dead-name-keeps-id", StableTable.stableNameToInt(name) == id, "dead id");
    check("pos-dead-name-hash-stable", name.hashCode() == hash, "dead hash");
    check("pos-dead-name-reflexive-only", name.equals(name), "reflexive");
    Object name2 = makeDoomedName();
    awaitClear(DOOMED_REF.get());
    check("neg-two-dead-names-not-equal", !name.equals(name2), "dead names equal");
  }

  private static void idExhaustionLegs() throws Exception {
    Field field = StableTable.class.getDeclaredField("next");
    field.setAccessible(true);
    AtomicLong counter = (AtomicLong) field.get(StableTable.RUNTIME);
    long saved = counter.get();
    try {
      counter.set(Long.MAX_VALUE);
      Object last = StablePtrOps.make(box("w304-last"));
      check("pos-id-last-positive-works", StablePtrOps.deRef(last) == ((StableTable.StablePtr) last).referent,
          "MAX id carrier");
      StablePtrOps.free(last);
      check("reg-id-overflow-ptr-refuses",
          refuses(() -> StablePtrOps.make(box("w304-over")), "exhausted"), "wrapped ptr id");
      check("reg-id-overflow-name-refuses",
          refuses(() -> StableTable.makeStableName(box("w304-over-name")), "exhausted"),
          "wrapped name id");
    } finally {
      counter.set(saved);
    }
    Object payload = box("w304-restored");
    Object carrier = StablePtrOps.make(payload);
    check("pos-id-alloc-after-restore", StablePtrOps.deRef(carrier) == payload, "restored");
    StablePtrOps.free(carrier);
  }

  private static ByteArray dialectInstrs() {
    ByteArray a = new ByteArray(6);
    byte[] program = new byte[] {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      a.writeInt8(i, program[i]);
    }
    return a;
  }

  private static HsArray ptrsOf(Object v) {
    HsArray t = new HsArray(1);
    t.write(0, v);
    return t;
  }

  private static Bco admitBco() {
    Fiber f = new Fiber(1000, 1000, false);
    HsArray ptrs = ptrsOf(box("w304-bco-target"));
    int st = BcoOps.newBCO(f, dialectInstrs(), new ByteArray(0), ptrs, 0L, new ByteArray(8));
    if (st != Abi.RETURN || !(f.r[0] instanceof Bco bco)) {
      throw new AssertionError("w304 bco admit failed: " + f.faultMessage());
    }
    return bco;
  }

  private static void bcoLegs() {
    Bco bco = admitBco();
    check("pos-bco-admit", bco.recheck() == null && bco.bitmap()[0] == 0L, "admit");
    check("pos-bco-bitmap-copy-isolated", bco.bitmap() != bco.bitmap(), "bitmap alias");
    Fiber wrap = new Fiber(1000, 1000, false);
    check("pos-bco-mkapupd0-wrap", BcoOps.mkApUpd0(wrap, bco) == Abi.RETURN
        && wrap.r[0] instanceof Thunk, "wrap");
    Thunk ap = (Thunk) wrap.r[0];
    check("pos-bco-ap0-info", ap.info == BcoOps.ap0Info() && ap.info.formalArity == 0, "info");
    // Entry selects ptrs[0] and ENTERs.
    Fiber entry = new Fiber(1000, 1000, false);
    entry.pushInfo(Stop.frame(0, 1));
    entry.r[0] = ap;
    Object selected = bco.ptrs().read(0);
    boolean entered = ap.enter(entry) == Abi.CONTINUE
        && entry.next.code.run(entry.next.label, entry) == Abi.ENTER && entry.r[0] == selected;
    check("pos-bco-entry-selects-ptr", entered, "entry");
    // Bitmap / arity bounds refusals.
    Fiber f1 = new Fiber(1000, 1000, false);
    ByteArray dirty = new ByteArray(8);
    dirty.writeInt8(7, (byte) 0x80);
    check("neg-bco-nonzero-bitmap-refuses",
        BcoOps.newBCO(f1, dialectInstrs(), new ByteArray(0), ptrsOf(box("x")), 0L, dirty)
            == Abi.FAULT && f1.faultMessage().contains("nonzero bitmap"), f1.faultMessage());
    Fiber f2 = new Fiber(1000, 1000, false);
    check("neg-bco-negative-arity-refuses",
        BcoOps.newBCO(f2, dialectInstrs(), new ByteArray(0), ptrsOf(box("x")), -1L, new ByteArray(8))
            == Abi.FAULT && f2.faultMessage().contains("negative arity"), f2.faultMessage());
    Fiber f3 = new Fiber(1000, 1000, false);
    check("neg-bco-short-bitmap-refuses",
        BcoOps.newBCO(f3, dialectInstrs(), new ByteArray(0), ptrsOf(box("x")), 0L, new ByteArray(7))
            == Abi.FAULT && f3.faultMessage().contains("bitmap length 7"), f3.faultMessage());
    // Unlink drift: shrink the ptr table after admission; wrap and entry refuse.
    Bco drifted = admitBco();
    Thunk ap2 = null;
    Fiber wf = new Fiber(1000, 1000, false);
    if (BcoOps.mkApUpd0(wf, drifted) == Abi.RETURN) {
      ap2 = (Thunk) wf.r[0];
    }
    drifted.ptrs().shrink(0);
    Fiber f4 = new Fiber(1000, 1000, false);
    check("neg-bco-unlink-refuses-wrap",
        BcoOps.mkApUpd0(f4, drifted) == Abi.FAULT && f4.faultMessage().contains("ptrs length 0"),
        f4.faultMessage());
    boolean entryRefused = false;
    if (ap2 != null) {
      Fiber ef = new Fiber(1000, 1000, false);
      ef.pushInfo(Stop.frame(0, 1));
      ef.r[0] = ap2;
      if (ap2.enter(ef) == Abi.CONTINUE) {
        int st = ef.next.code.run(ef.next.label, ef);
        entryRefused = st == Abi.FAULT && ef.faultMessage() != null
            && ef.faultMessage().contains("ptrs length 0");
      }
    }
    check("neg-bco-unlink-refuses-entry", entryRefused, "entry after unlink");
    // Post-admission bitmap input mutation cannot reach the copied bitmap.
    ByteArray bitmap = new ByteArray(8);
    Fiber f5 = new Fiber(1000, 1000, false);
    int st = BcoOps.newBCO(f5, dialectInstrs(), new ByteArray(0), ptrsOf(box("y")), 0L, bitmap);
    bitmap.writeInt8(0, (byte) 0x7f);
    check("pos-bco-bitmap-input-copied",
        st == Abi.RETURN && ((Bco) f5.r[0]).recheck() == null, "copied bitmap");
  }

  public static void main(String[] args) {
    try {
      stablePtrLegs();
      stableNameLegs();
      stableNameGcLegs();
      idExhaustionLegs();
      bcoLegs();
    } catch (Throwable t) {
      failures++;
      System.out.println("FAIL w304-harness :: " + t);
      t.printStackTrace(System.out);
    }
    System.out.println("stable-bco-w304-cases " + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
