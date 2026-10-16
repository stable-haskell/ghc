// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;

/**
 * Physical administrative-cache lifetime for THUNK observation (Goal 0024
 * THUNK/PAP seam, carrier22/3 lineage).
 *
 * <p>SCOPE: only whether the static observation caches retain a released
 * THUNK site's {@link Code}, canonical THUNK {@link Info}, and guest
 * statics element once every strong guest edge is dropped — plus a
 * live-Info stability control. NOT in scope: exact Haskell weak timing,
 * {@code Weak#}-firing equivalence, or any GC-timing claim. This check
 * claims no oracle semantics; a cleared {@link WeakReference} proves only
 * Java-level unrootedness from the administrative maps, never a Haskell
 * lifetime rule.
 *
 * <p>Legs (run in order; the run stops at the first RED):
 *
 * <ul>
 *   <li>{@code release wherefrom hit}, {@code release unpack hit}, {@code
 *       release struct pinned}: admission preconditions — the factory's
 *       fresh dynamic empty-env THUNK must observe through {@link
 *       WhereFromOps#whereFrom} (hit, {@code w[0]==1}) and {@link
 *       UnpackClosureOps#unpack} (the pinned triple with {@code r[0]}
 *       the attached heap struct). RUNTIME-RED until the integrator's
 *       gate widening (lazy attach + publish + THUNK admission) lands.
 *   <li>{@code release code clears}, {@code release info clears}, {@code
 *       release guest clears}: after the factory drops every strong ref,
 *       the bounded GC sequence must clear all three weak refs, proving
 *       the forward map, the ordinal map, and the IPE registry keep no
 *       strong edge to the released site. Each leg names its survivor.
 *       RUNTIME-RED while any static cache retains the site strongly.
 *   <li>{@code live *}: a separately retained (strongly held) live Info,
 *       observed before GC, keeps the identical image struct address and
 *       the identical unpack ordinal across the same bounded GC sequence
 *       (weak keys must not disturb live descriptors).
 * </ul>
 *
 * <p>Trust-order canaries and publish-failure legs already live in {@link
 * WhereFromCheck} and are not duplicated here. THUNK data-image, ordinal
 * chain, drift, CAF/state, and PAP legs live in {@link
 * WhereFromThunkPapCheck} and {@code UnpackThunkPapCheck} and are not
 * duplicated here either.
 *
 * <p>GC discipline mirrors the bounded cache-lifetime pattern of {@code
 * StablePtrCellCheck} ({@code gcPressure} + {@code awaitClear}: 20 x 64KiB
 * pressure plus {@code System.gc()}, at most 60 iterations with a 25ms
 * nap, fixed bound, no infinite wait). Setup methods return ONLY weak
 * refs; every strong ref dies with the factory frame before any GC runs.
 *
 * <p>STATUS: RED/unverified — source-only, against the adopted contract
 * and the existing gate signatures ({@code cafThunk}/{@code thunkBlock}/
 * {@code markTrusted}); runs only in the coordinator's assembled checks
 * batch. No production seam or hook is used or added.
 *
 * <p>Run: {@code timeout 120 java --enable-native-access=ALL-UNNAMED -Xmx1g
 * -cp <rts>:<rts-test> ghcjvm.rts.ThunkPapPublicationCheck}.
 */
public final class ThunkPapPublicationCheck {
  private ThunkPapPublicationCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  /**
   * Minimal fresh (never static) trusted stub Code owning a guest {@code
   * Object[]} statics root, simulating a generated Code's statics. Serves
   * the one canonical THUNK descriptor for trust self-lookup and fails
   * loudly if ever entered (observations never enter).
   */
  private static final class ReleaseCode extends Code {
    final Object[] statics;
    Info bound;

    ReleaseCode(Object[] statics) {
      this.statics = statics;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("ThunkPapPublicationCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      if (label != 0 || bound == null) {
        throw new AssertionError("ThunkPapPublicationCheck: unbound label " + label);
      }
      return bound;
    }
  }

  /** Only weak refs escape the release factory; nothing strong. */
  private record ReleaseRefs(WeakReference<Code> code,
      WeakReference<Info> info,
      WeakReference<Object> guest) {}

  /**
   * Builds one fresh trusted site (stub Code + guest statics, canonical
   * empty-env {@code thunkBlock} Info, dynamic empty-env THUNK), observes
   * it once via {@code whereFrom} and once via {@code unpack}, and returns
   * ONLY weak refs to the Code, the Info, and one guest statics element.
   */
  private static ReleaseRefs releaseSetup() {
    ReleaseCode code = new ReleaseCode(new Object[] {new Object()});
    Info info = Info.thunkBlock(code, 0, "ttp-release", 0, 0, 0, 0, false);
    code.bound = info;
    code.markTrusted();
    Thunk thunk = new Thunk(info);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      int whereStatus = WhereFromOps.whereFrom(f, thunk, out.addr(0));
      check("release wherefrom hit", whereStatus == Abi.RETURN && f.w[0] == 1);
      Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      int unpackStatus = UnpackClosureOps.unpack(g, thunk);
      check("release unpack hit", unpackStatus == Abi.RETURN
          && g.r[0] instanceof Addr
          && g.r[1] instanceof ByteArray
          && g.r[2] instanceof HsArray);
      check("release struct pinned", g.r[0] == info.heapInfo().structAddr());
    }
    return new ReleaseRefs(
        new WeakReference<Code>(code),
        new WeakReference<Info>(info),
        new WeakReference<Object>(code.statics[0]));
  }

  /** Allocation pressure plus one explicit GC (mirrors StablePtrCellCheck). */
  private static void gcPressure() {
    for (int i = 0; i < 20; i++) {
      byte[] junk = new byte[1 << 16];
      if (junk.length == 0) {
        throw new AssertionError("unreachable");
      }
    }
    System.gc();
  }

  private static void nap() {
    try {
      Thread.sleep(25);
    } catch (InterruptedException interrupted) {
      Thread.currentThread().interrupt();
      throw new AssertionError("interrupted", interrupted);
    }
  }

  /**
   * Bounded clear wait (mirrors StablePtrCellCheck: at most 60 rounds, no
   * infinite wait). Failure names the surviving ref.
   */
  private static void awaitClear(String name, WeakReference<?> ref) {
    boolean cleared = ref.get() == null;
    for (int i = 0; i < 60 && !cleared; i++) {
      gcPressure();
      nap();
      cleared = ref.get() == null;
    }
    check(name, cleared);
  }

  /** Release probe: a fully dropped site must clear from every static cache. */
  private static void releaseLeg() {
    ReleaseRefs refs = releaseSetup();
    awaitClear("release code clears", refs.code);
    awaitClear("release info clears", refs.info);
    awaitClear("release guest clears", refs.guest);
  }

  /**
   * Live-Info stability control: a strongly held live Info keeps the
   * identical image struct address and the identical unpack ordinal across
   * the same bounded GC sequence.
   */
  private static void liveLeg() {
    ReleaseCode code = new ReleaseCode(new Object[] {new Object()});
    Info info = Info.thunkBlock(code, 0, "ttp-live", 0, 0, 0, 0, false);
    code.bound = info;
    code.markTrusted();
    Thunk thunk = new Thunk(info);
    Addr structBefore;
    long ordinalBefore;
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      int whereStatus = WhereFromOps.whereFrom(f, thunk, out.addr(0));
      check("live wherefrom hit", whereStatus == Abi.RETURN && f.w[0] == 1);
      Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      int unpackStatus = UnpackClosureOps.unpack(g, thunk);
      check("live unpack hit", unpackStatus == Abi.RETURN
          && g.r[0] instanceof Addr
          && g.r[1] instanceof ByteArray
          && g.r[2] instanceof HsArray);
      structBefore = (Addr) g.r[0];
      ordinalBefore = ((ByteArray) g.r[1]).readInt64(0);
      check("live struct pinned", structBefore == info.heapInfo().structAddr());
      check("live ordinal nonzero", ordinalBefore != 0);
    }
    WeakReference<Info> liveWeak = new WeakReference<>(info);
    for (int i = 0; i < 60; i++) {
      gcPressure();
      nap();
    }
    check("live info retained", liveWeak.get() == info);
    // No out-buffer here: the stability control re-unpacks only (the
    // unused segment tripped -Werror; dropped, assertions unchanged).
    Fiber g2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    int restatus = UnpackClosureOps.unpack(g2, thunk);
    check("live re-unpack hit", restatus == Abi.RETURN
        && g2.r[0] instanceof Addr
        && g2.r[1] instanceof ByteArray);
    check("live struct identical", g2.r[0] == structBefore);
    check("live ordinal identical", ((ByteArray) g2.r[1]).readInt64(0) == ordinalBefore);
    check("live heap record unmoved", info.heapInfo().structAddr() == structBefore);
    Thunk.touch(code);
    Thunk.touch(info);
    Thunk.touch(thunk);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: ThunkPapPublicationCheck");
    }
    releaseLeg();
    liveLeg();
    System.out.println("ThunkPapPublicationCheck: " + checks + " checks passed");
  }
}
