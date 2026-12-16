// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.util.HashSet;
import java.util.List;

/**
 * Focused pins for the bounded {@code anyToAddr#} / {@code addrToAny#}
 * identity round-trip ({@link HeapAddrOps}).
 *
 * <p>Covers: the exact-method-descriptor pins; the round-trip
 * discriminators (same original plus distinct wrappers equal,
 * structurally equal originals unequal, inverse {@code ==} original) over
 * constructors, functions/PAPs, and thunks; the throwing-thunk never-entered
 * probe (accepted as opaque identity, code never runs, state never read);
 * the explicit-refusal battery for {@code fromValue} (null, Addr, vector,
 * numeric, unboxed, StablePtr, cell, and JDK carriers — all without
 * entering, with {@code w[0]} and the explicit stack untouched) and for
 * {@code toValue} (null, PURE/STATIC/NATIVE, displaced, invalid
 * provenance, non-Addr carriers); the HRP PAIRED leg (a sole
 * {@code ConN -> Addr -> anchor} chain does NOT keep the original weak key
 * live, while a separate direct semantic root DOES — the anchor is
 * physically strong but semantically invisible); and a spot-check that
 * managed numeric/ordered/memory/store/CAS uses refuse with the destination
 * unchanged (the guards themselves are integrator-tested on {@link Addr}).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.HeapAddrCheck}. Prints one deterministic summary line.
 */
public final class HeapAddrCheck {
  private HeapAddrCheck() {}

  private static int checks;
  private static final long SENTINEL = 0x123456789abcdef0L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("HeapAddrCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Thunk code that fails loud if the round-trip ever enters it. */
  private static final class NeverEntered extends Code {
    static boolean entered;

    @Override
    public int run(int label, Fiber f) {
      entered = true;
      throw new AssertionError("HeapAddrCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      entered = true;
      throw new AssertionError("HeapAddrCheck: thunk info read");
    }
  }

  private static final Info BOX_INFO = Info.constructor("HeapAddrCheck.Box", 1,
      new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Thunk thunk() {
    return new Thunk(Info.thunk(new NeverEntered(), 0, "heapaddr-probe"));
  }

  private static final Info FUN_INFO = Info.blockWithFormal(
      new NeverEntered(), 0, Abi.FUNCTION, "heapaddr-fun", 0, 0, 1, 0, 0);

  private static String refusedOf(Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      return String.valueOf(e.getMessage());
    }
    throw new AssertionError("HeapAddrCheck: refusal missing");
  }

  private static void descriptors() throws Exception {
    java.lang.reflect.Method from = HeapAddrOps.class.getMethod("fromValue", Object.class);
    check("descriptor.fromValue",
        java.lang.reflect.Modifier.isStatic(from.getModifiers())
            && java.lang.reflect.Modifier.isPublic(from.getModifiers())
            && from.getReturnType() == Addr.class);
    java.lang.reflect.Method to = HeapAddrOps.class.getMethod("toValue", Addr.class);
    check("descriptor.toValue",
        java.lang.reflect.Modifier.isStatic(to.getModifiers())
            && java.lang.reflect.Modifier.isPublic(to.getModifiers())
            && to.getReturnType() == Object.class);
    java.lang.reflect.Method anyToAddr =
        HeapAddrOps.class.getMethod("anyToAddr", Fiber.class, Object.class);
    check("descriptor.anyToAddr", anyToAddr.getReturnType() == int.class);
    java.lang.reflect.Method addrToAny =
        HeapAddrOps.class.getMethod("addrToAny", Fiber.class, Object.class);
    check("descriptor.addrToAny", addrToAny.getReturnType() == int.class);
    int fromCount = 0;
    int toCount = 0;
    for (java.lang.reflect.Method m : HeapAddrOps.class.getMethods()) {
      if (m.getName().equals("fromValue")) {
        fromCount++;
      }
      if (m.getName().equals("toValue")) {
        toCount++;
      }
    }
    check("descriptor.fromValue-unique", fromCount == 1);
    check("descriptor.toValue-unique", toCount == 1);
  }

  private static void roundTrip(String name, Object original) {
    NeverEntered.entered = false;
    Addr m1 = HeapAddrOps.fromValue(original);
    Addr m2 = HeapAddrOps.fromValue(original);
    check(name + " managed-zero",
        m1.profile() == Addr.Profile.MANAGED && m1.token == 0L
            && m2.profile() == Addr.Profile.MANAGED && m2.token == 0L);
    check(name + " same-original-equal", m1.eq(m2) && Addr.eqCarrier(m1, m2));
    check(name + " inverse-identical",
        HeapAddrOps.toValue(m1) == original && HeapAddrOps.toValue(m2) == original);
    check(name + " never-entered", !NeverEntered.entered);
    // Zero displacement still inverts; nonzero does not.
    check(name + " plus-zero-inverts", HeapAddrOps.toValue(m1.plus(0L)) == original);
    String displaced = refusedOf(() -> HeapAddrOps.toValue(m1.plus(8L)));
    check(name + " displaced-refuses",
        displaced.startsWith("REFUSED") && displaced.contains("addrToAny#"));
    // Status entries agree with the pure pair.
    Fiber f = fiber();
    check(name + " status-wrap", HeapAddrOps.anyToAddr(f, original) == Abi.RETURN);
    check(name + " status-wrap-value",
        f.r[0] instanceof Addr wrapped && HeapAddrOps.toValue(wrapped) == original);
    Fiber g = fiber();
    check(name + " status-unwrap", HeapAddrOps.addrToAny(g, m1) == Abi.RETURN);
    check(name + " status-unwrap-value", g.r[0] == original);
    check(name + " stack-untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0
            && g.stackDepthWords() == 0 && g.stackDepthRefs() == 0);
  }

  private static void roundTrips() {
    roundTrip("con-c0", new Con.C0(BOX_INFO));
    roundTrip("con-r1", box(box("payload")));
    Info quint = Info.constructor("HeapAddrCheck.Quint", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF});
    Con quintCon = Con.make(quint, new long[0],
        new Object[] {box("a"), box("b"), box("c"), box("d"), box("e")});
    // W25 wide-flat evolution: five lifted refs now allocate flat R5, not ConN.
    check("con-r5-shape", quintCon instanceof Con.R5);
    roundTrip("con-r5", quintCon);
    // Genuine beyond-flat ConN leg (nine refs: R5..R8 cover 5..8, so 9 stays ConN).
    Info nona = Info.constructor("HeapAddrCheck.Nona", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF,
            Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF});
    Con conn = Con.make(nona, new long[0],
        new Object[] {box("a"), box("b"), box("c"), box("d"), box("e"),
            box("f"), box("g"), box("h"), box("i")});
    check("con-conn-shape", conn instanceof Con.ConN);
    roundTrip("con-conn", conn);
    roundTrip("fun", Pap.ofFunction(FUN_INFO));
    Pap pap = Pap.ofN(Pap.descriptor("heapaddr-pap"), FUN_INFO,
        new long[] {7L}, new Object[] {box("cap")},
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    roundTrip("pap", pap);
    Thunk t = thunk();
    check("thunk starts-unevaluated", t.stateAcquire() == Thunk.UNEVALUATED);
    roundTrip("thunk", t);
    check("thunk still-unevaluated", t.stateAcquire() == Thunk.UNEVALUATED);
    roundTrip("carrier-mutvar", new MutVar(box("m")));
    roundTrip("carrier-mvar", new MVar());
    roundTrip("carrier-tvar", new TVar(box("tv"), java.util.List.of()));
    roundTrip("carrier-hsarray", new HsArray(2));
    roundTrip("carrier-bytearray", new ByteArray(8));
    // Structurally equal originals are NOT equal: identity, not structure.
    // Twins ride the genuine ConN leg so ConN identity semantics stay pinned.
    Con left = Con.make(nona, new long[0],
        new Object[] {box("a"), box("b"), box("c"), box("d"), box("e"),
            box("f"), box("g"), box("h"), box("i")});
    Con right = Con.make(nona, new long[0],
        new Object[] {box("a"), box("b"), box("c"), box("d"), box("e"),
            box("f"), box("g"), box("h"), box("i")});
    Addr ml = HeapAddrOps.fromValue(left);
    Addr mr = HeapAddrOps.fromValue(right);
    check("structural-twins-unequal", !ml.eq(mr) && !Addr.eqCarrier(ml, mr));
    check("cross-profile-false",
        !ml.eq(Addr.pure(0L)) && !Addr.pure(0L).eq(ml)
            && !ml.eq(Addr.staticBytes(new byte[] {1})));
  }

  private static void expectWrapRefused(String name, Object value) {
    NeverEntered.entered = false;
    String pure = refusedOf(() -> HeapAddrOps.fromValue(value));
    check(name + " pure-needle",
        pure.startsWith("REFUSED") && pure.contains("anyToAddr#"));
    Fiber f = fiber();
    f.w[0] = SENTINEL;
    int status = HeapAddrOps.anyToAddr(f, value);
    check(name + " status", status == Abi.FAULT);
    check(name + " fault-needle",
        f.faultMessage() != null && f.faultMessage().contains("REFUSED")
            && f.faultMessage().contains("anyToAddr#"));
    check(name + " w0-preserved", f.w[0] == SENTINEL);
    check(name + " stack-untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check(name + " never-entered", !NeverEntered.entered);
  }

  private static void wrapRefusals() {
    expectWrapRefused("wrap.null", null);
    expectWrapRefused("wrap.pure-addr", Addr.pure(7L));
    expectWrapRefused("wrap.static-addr", Addr.staticBytes(new byte[] {0x41}));
    try (NativeSegment seg = new NativeSegment(Long.BYTES)) {
      expectWrapRefused("wrap.native-addr", Addr.nativeAddr(seg, 0L));
    }
    expectWrapRefused("wrap.managed-addr", HeapAddrOps.fromValue(box("no-double-wrap")));
    expectWrapRefused("wrap.vector", VecCarrier.broadcast(VecCarrier.Kind.I32x4, 0L));
    expectWrapRefused("wrap.long", 5L);
    expectWrapRefused("wrap.integer", 5);
    expectWrapRefused("wrap.double", 1.5d);
    expectWrapRefused("wrap.character", 'x');
    expectWrapRefused("wrap.boolean", Boolean.TRUE);
    expectWrapRefused("wrap.string", "heapaddr");
    expectWrapRefused("wrap.long-array", new long[] {1L});
    expectWrapRefused("wrap.object-array", new Object[] {box("e")});
    expectWrapRefused("wrap.byte-array-jdk", new byte[] {1});
    expectWrapRefused("wrap.stableptr", StableTable.RUNTIME.mkPtr(box("sp")));
    // MutVar/MVar/TVar/HsArray/ByteArray are genuine heap carriers and
    // round-trip by identity (see roundTrips): anyToAddr# is the identity
    // move for every lifted closure, mutable cells included.
    expectWrapRefused("wrap.plain-object", new Object());
    try {
      HeapAddrOps.anyToAddr(null, box("f"));
      throw new AssertionError("HeapAddrCheck: null fiber admitted");
    } catch (NullPointerException expected) {
      checks++;
    }
  }

  private static void expectUnwrapRefused(String name, Object carrier) {
    if (carrier instanceof Addr addr) {
      String pure = refusedOf(() -> HeapAddrOps.toValue(addr));
      check(name + " pure-needle",
          pure.startsWith("REFUSED") && pure.contains("addrToAny#"));
    } else if (carrier == null) {
      String pure = refusedOf(() -> HeapAddrOps.toValue(null));
      check(name + " pure-needle",
          pure.startsWith("REFUSED") && pure.contains("addrToAny#"));
    } else {
      // Non-Addr carriers never reach the pure inverse (it takes Addr):
      // the status entry refuses them with no checkcast. One leg pins that
      // the pure entry point itself is Addr-typed (see descriptors()).
      checks++;
    }
    Fiber f = fiber();
    f.w[0] = SENTINEL;
    int status = HeapAddrOps.addrToAny(f, carrier);
    check(name + " status", status == Abi.FAULT);
    check(name + " fault-needle",
        f.faultMessage() != null && f.faultMessage().contains("REFUSED")
            && f.faultMessage().contains("addrToAny#"));
    check(name + " w0-preserved", f.w[0] == SENTINEL);
    check(name + " stack-untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  private static void unwrapRefusals() throws Exception {
    expectUnwrapRefused("unwrap.null", null);
    expectUnwrapRefused("unwrap.pure", Addr.pure(3L));
    expectUnwrapRefused("unwrap.static", Addr.staticBytes(new byte[] {0x41}));
    try (NativeSegment seg = new NativeSegment(Long.BYTES)) {
      expectUnwrapRefused("unwrap.native", Addr.nativeAddr(seg, 0L));
    }
    Object original = box("provenance");
    Addr m = HeapAddrOps.fromValue(original);
    expectUnwrapRefused("unwrap.displaced-plus", m.plus(8L));
    expectUnwrapRefused("unwrap.displaced-minus", m.plus(-1L));
    // Invalid provenance: a non-MANAGED address (unforgeable as MANAGED
    // without the opaque anchor through the public API) refuses through the
    // restricted accessor instead of casting or accepting. W13-3 slim: the
    // profile is derived from the owner, so the legacy (MANAGED, Object)
    // mismatch is unrepresentable; a STATIC owner and a PURE null owner
    // exercise the same non-MANAGED refusal with the addrToAny# needle.
    Constructor<Addr> ctor =
        Addr.class.getDeclaredConstructor(long.class, Object.class);
    ctor.setAccessible(true);
    Addr badAnchor = ctor.newInstance(0L, new byte[0]);
    expectUnwrapRefused("unwrap.bad-provenance", badAnchor);
    Addr nullAnchor = ctor.newInstance(0L, (Object) null);
    expectUnwrapRefused("unwrap.null-provenance", nullAnchor);
    // Non-Addr carriers refuse at the status entry (the pure inverse takes
    // Addr, so these never reach it — no checkcast, no silent accept).
    expectUnwrapRefused("unwrap.stableptr", StableTable.RUNTIME.mkPtr(box("sp")));
    expectUnwrapRefused("unwrap.string", "heapaddr");
    expectUnwrapRefused("unwrap.long", 9L);
    expectUnwrapRefused("unwrap.con", box("not-an-addr"));
    expectUnwrapRefused("unwrap.vector", VecCarrier.broadcast(VecCarrier.Kind.I64x2, 0L));
    try {
      HeapAddrOps.addrToAny(null, m);
      throw new AssertionError("HeapAddrCheck: null fiber admitted");
    } catch (NullPointerException expected) {
      checks++;
    }
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Park a fiber on an empty MVar through the real park path (RC-2 gate). */
  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  private static HashSet<Object> deathKeys(WeakTrace.PassResult p) {
    HashSet<Object> keys = new HashSet<>();
    for (WeakTrace.Death d : p.deathRecords) {
      keys.add(d.key);
    }
    return keys;
  }

  /**
   * HRP PAIRED leg: the anchor is physically strong (the referent stays
   * valid while the Addr is reachable) but semantically invisible (the
   * tracer stops before it, so an address-only-referenced original still
   * reads dead).
   */
  private static void hrpPaired() throws Exception {
    // Genuine ConN carrier: nine refs stay beyond the W25 R5..R8 flat shapes.
    Info carrierInfo = Info.constructor("HeapAddrCheck.Carrier", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF,
            Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF});
    Fiber mut = fresh();
    Fiber parked = parkOn(new MVar());

    // Leg A: the sole ConN -> Addr -> anchor chain does NOT keep the
    // original weak key live.
    Weak.resetForTest();
    Object originalA = box("original-a");
    check("hrp.mk-a", Weak.mkNoFinalizer(mut, originalA, box("v-a")) == Abi.RETURN);
    Addr addrA = HeapAddrOps.fromValue(originalA);
    Object carrierA = Con.make(carrierInfo, new long[0],
        new Object[] {addrA, box("pad-a1"), box("pad-a2"), box("pad-a3"), box("pad-a4"),
            box("pad-a5"), box("pad-a6"), box("pad-a7"), box("pad-a8")});
    check("hrp.carrier-conn-a", carrierA instanceof Con.ConN);
    RootSnapshot snapA = new RootSnapshot.Builder()
        .addFiber(parked).rtsRoots(List.of(carrierA)).build();
    WeakTrace.PassResult passA = WeakTrace.runPass(parked, snapA);
    check("hrp.sole-chain-dies",
        !passA.aborted && passA.deaths == 1 && deathKeys(passA).contains(originalA));
    check("hrp.anchor-still-strong-a", Addr.anchorReferent(addrA) == originalA);

    // Leg B: the same chain PLUS a separate direct semantic root DOES keep
    // the original live.
    Weak.resetForTest();
    Object originalB = box("original-b");
    check("hrp.mk-b", Weak.mkNoFinalizer(mut, originalB, box("v-b")) == Abi.RETURN);
    Addr addrB = HeapAddrOps.fromValue(originalB);
    Object carrierB = Con.make(carrierInfo, new long[0],
        new Object[] {addrB, box("pad-b1"), box("pad-b2"), box("pad-b3"), box("pad-b4"),
            box("pad-b5"), box("pad-b6"), box("pad-b7"), box("pad-b8")});
    RootSnapshot snapB = new RootSnapshot.Builder()
        .addFiber(parked).rtsRoots(List.of(carrierB, originalB)).build();
    WeakTrace.PassResult passB = WeakTrace.runPass(parked, snapB);
    check("hrp.direct-root-keeps",
        !passB.aborted && passB.deaths == 0);
    check("hrp.anchor-still-strong-b", Addr.anchorReferent(addrB) == originalB);
    Weak.resetForTest();
  }

  /** Spot-check: managed uses outside the round-trip refuse (guards owned by Addr). */
  private static void guardSpot() {
    Object original = box("guard");
    Object twin = box("guard");
    Addr m1 = HeapAddrOps.fromValue(original);
    Addr m2 = HeapAddrOps.fromValue(original);
    Addr mt = HeapAddrOps.fromValue(twin);
    check("spot.same-original", m1.eq(m2));
    check("spot.twins-unequal", !m1.eq(mt));
    Addr m1b = m1.plus(8L);
    check("spot.plus-keeps-anchor", Addr.anchorReferent(m1b) == original && m1b.token == 8L);
    check("spot.minus-same-original", m1b.minus(m1) == 8L);
    String crossMinus = refusedOf(() -> mt.minus(m1));
    check("spot.minus-cross-refuses", crossMinus.startsWith("REFUSED"));
    check("spot.rem-refuses", refusedOf(() -> m1.rem(8L)).startsWith("REFUSED"));
    check("spot.lt-refuses", refusedOf(() -> m1.lt(m2)).startsWith("REFUSED"));
    check("spot.le-refuses", refusedOf(() -> m1.le(m2)).startsWith("REFUSED"));
    check("spot.gt-refuses", refusedOf(() -> m1.gt(m2)).startsWith("REFUSED"));
    check("spot.ge-refuses", refusedOf(() -> m1.ge(m2)).startsWith("REFUSED"));
    check("spot.toInt-refuses", refusedOf(m1::toInt).startsWith("REFUSED"));
    check("spot.read-refuses", refusedOf(() -> m1.readInt8Off(0L)).startsWith("REFUSED"));
    check("spot.write-refuses",
        refusedOf(() -> m1.writeInt8Off(0L, (byte) 1)).startsWith("REFUSED"));
    check("spot.cas-addr-refuses",
        refusedOf(() -> AddrPointerAtomicOps.casAddr(m1, Addr.pure(0L), Addr.pure(0L)))
            .startsWith("REFUSED"));
    check("spot.exchange-refuses",
        refusedOf(() -> AddrPointerAtomicOps.exchangeAddr(m1, Addr.pure(0L)))
            .startsWith("REFUSED"));
    check("spot.narrow-cas-refuses",
        refusedOf(() -> NarrowAddrCasOps.casWord8(m1, 0L, 1L)).startsWith("REFUSED"));
    // Pointer stores refuse a managed target before mutation.
    try (NativeSegment dst = new NativeSegment(Long.BYTES)) {
      Addr base = Addr.nativeAddr(dst, 0L);
      dst.setLong(0L, 0x123456789AL);
      String storeRefusal =
          refusedOf(() -> NativePointerStoreOps.writeAddrOff(base, 0L, m1));
      check("spot.store-refuses", storeRefusal.startsWith("REFUSED"));
      check("spot.store-destination-unchanged", dst.getLong(0L) == 0x123456789AL);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: HeapAddrCheck");
    }
    descriptors();
    roundTrips();
    wrapRefusals();
    unwrapRefusals();
    hrpPaired();
    guardSpot();
    System.out.println("heapaddr-cases " + checks);
  }
}
