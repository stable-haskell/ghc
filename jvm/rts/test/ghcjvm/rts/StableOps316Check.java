// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Goal 0037 ops316 W277 strict-provenance triad for
 * {@link StablePtrOps} (see Note [Unlifted StablePtr word-lane carrier]).
 *
 * <p>Regression: in the pure profile {@code Addr.pure(live id)} and boxed
 * {@code Long(live id)} resolved through the word lane, and a forged
 * same-id carrier with copied edges passed the ownership probe — so a
 * bare word (or a look-alike object) could deref/equal/free a live
 * pointer it never registered. Positive (+): the identical
 * runtime-registered carrier (unlifted) and a registered lifted cell
 * load pass pure; under explicit {@code ghcjvm.allowUserFfi=true} the
 * legacy pure-{@code Addr}/{@code Long} id exchange resolves valid live
 * ids to the identical carrier. Adversarial (-): stale, forged
 * same-id, inert, null, unknown, and invalid-edge carriers refuse with
 * the consistent non-carrier / not-owned / stale diagnostics on every
 * caller, pure and FFI alike, and the genuine carrier stays live.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.StableOps316Check}.
 */
public final class StableOps316Check {
  private StableOps316Check() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expectMsg(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)
          && failure.getMessage() != null
          && failure.getMessage().contains(cause)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got "
              + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static void freeIfLive(StableTable.StablePtr ptr) {
    if (ptr != null && StableTable.RUNTIME.contains(ptr)) {
      StableTable.RUNTIME.free(ptr.id);
    }
  }

  private static void setPureProfile() {
    System.clearProperty("ghcjvm.allowUserFfi");
  }

  private static void setFfiProfile() {
    System.setProperty("ghcjvm.allowUserFfi", "true");
  }

  private static void restoreProfile(String saved) {
    if (saved == null) {
      System.clearProperty("ghcjvm.allowUserFfi");
    } else {
      System.setProperty("ghcjvm.allowUserFfi", saved);
    }
  }

  /** Regression: bare live-id words granted authority in the pure profile. */
  private static void regressionBareWordsRefusedPure() {
    Object payload = new Object();
    StableTable.StablePtr live = StableTable.RUNTIME.mkPtr(payload);
    try {
      Addr addrWord = Addr.pure(live.id);
      Long longWord = Long.valueOf(live.id);
      expectMsg("regression-addr-pure-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(addrWord));
      expectMsg("regression-addr-pure-equal-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.equal(addrWord, live));
      expectMsg("regression-addr-pure-free-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.free(addrWord));
      expectMsg("regression-addr-pure-require-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.requireCarrier(addrWord));
      expectMsg("regression-long-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(longWord));
      expectMsg("regression-long-equal-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.equal(longWord, longWord));
      expectMsg("regression-long-free-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.free(longWord));
      expectMsg("regression-long-require-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.requireCarrier(longWord));
      check("regression-genuine-still-live",
          StableTable.RUNTIME.contains(live) && StablePtrOps.deRef(live) == payload);
    } finally {
      freeIfLive(live);
    }
  }

  /** Positive pure: unlifted identical carrier and registered lifted cell. */
  private static void positivePureCarrierAndCell() {
    Object payload = new Object();
    StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr(payload);
    StableTable.StablePtr other = StableTable.RUNTIME.mkPtr("cell-other");
    try {
      check("positive-unlifted-deref", StablePtrOps.deRef(ptr) == payload);
      check("positive-unlifted-equal-self", StablePtrOps.equal(ptr, ptr) == 1L);
      check("positive-unlifted-equal-other", StablePtrOps.equal(ptr, other) == 0L);
      check("positive-unlifted-require-identical", StablePtrOps.requireCarrier(ptr) == ptr);

      ByteArray cell = new ByteArray(16);
      StablePtrCells.writeStablePtrArray(cell, 0, ptr);
      Object loaded = StablePtrCells.readStablePtrArray(cell, 0);
      check("positive-registered-cell-identical", loaded == ptr);
      check("positive-registered-cell-deref", StablePtrOps.deRef(loaded) == payload);
      check("positive-registered-cell-equal", StablePtrOps.equal(loaded, ptr) == 1L);
      check("positive-registered-cell-require", StablePtrOps.requireCarrier(loaded) == ptr);

      StablePtrOps.free(loaded);
      check("positive-registered-cell-free", !StableTable.RUNTIME.contains(ptr));
    } finally {
      freeIfLive(ptr);
      freeIfLive(other);
    }
  }

  /** Adversarial pure: forged same-id, invalid edges, inert, null, unknown. */
  private static void adversarialPureRefusals() {
    Object payload = new Object();
    StableTable.StablePtr live = StableTable.RUNTIME.mkPtr(payload);
    StableTable.StablePtr other = StableTable.RUNTIME.mkPtr("edge-owner");
    try {
      // Forged same-id object with the genuine carrier's copied edges.
      StableTable.StablePtr forged =
          new StableTable.StablePtr(live.id, payload, live.edge);
      expectMsg("adversarial-forged-deref-refused", IllegalStateException.class,
          "not owned by the runtime table", () -> StablePtrOps.deRef(forged));
      expectMsg("adversarial-forged-equal-refused", IllegalStateException.class,
          "not owned by the runtime table", () -> StablePtrOps.equal(forged, live));
      expectMsg("adversarial-forged-free-refused", IllegalStateException.class,
          "not owned by the runtime table", () -> StablePtrOps.free(forged));
      expectMsg("adversarial-forged-require-refused", IllegalStateException.class,
          "not owned by the runtime table", () -> StablePtrOps.requireCarrier(forged));
      check("adversarial-forged-genuine-still-live",
          StableTable.RUNTIME.contains(live) && StablePtrOps.deRef(live) == payload);

      // Invalid ownership: null edge, another carrier's edge, unknown id.
      StableTable.StablePtr nullEdge = new StableTable.StablePtr(live.id, payload, null);
      expectMsg("adversarial-null-edge-refused", IllegalStateException.class,
          "not owned by the runtime table", () -> StablePtrOps.deRef(nullEdge));
      StableTable.StablePtr wrongEdge =
          new StableTable.StablePtr(live.id, payload, other.edge);
      expectMsg("adversarial-wrong-edge-refused", IllegalStateException.class,
          "not owned by the runtime table", () -> StablePtrOps.deRef(wrongEdge));
      StableTable.StablePtr unknownId =
          new StableTable.StablePtr(424242L, payload, live.edge);
      expectMsg("adversarial-unknown-id-object-refused", IllegalStateException.class,
          "not owned by the runtime table", () -> StablePtrOps.deRef(unknownId));

      // Inert words carry live-id bits but no authority, on either lane.
      expectMsg("adversarial-inert-addr-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(Addr.inertWord(live.id)));
      ByteArray backing = new ByteArray(16);
      backing.writeInt64(0, live.id);
      Object inertCell = StablePtrCells.readStablePtrArray(backing, 0);
      expectMsg("adversarial-inert-cell-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(inertCell));
      expectMsg("adversarial-inert-cell-free-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.free(inertCell));

      // Null and unknown words refuse as non-carrier on every caller.
      expectMsg("adversarial-null-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier null", () -> StablePtrOps.deRef(null));
      expectMsg("adversarial-null-equal-refused", IllegalStateException.class,
          "non-StablePtr carrier null", () -> StablePtrOps.equal(null, live));
      expectMsg("adversarial-null-free-refused", IllegalStateException.class,
          "non-StablePtr carrier null", () -> StablePtrOps.free(null));
      expectMsg("adversarial-unknown-addr-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(Addr.pure(424242L)));
      expectMsg("adversarial-unknown-long-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(Long.valueOf(424242L)));
      expectMsg("adversarial-null-addr-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(Addr.nullAddr()));
      check("adversarial-genuine-unaffected",
          StableTable.RUNTIME.contains(live) && StablePtrOps.deRef(live) == payload);
    } finally {
      freeIfLive(live);
      freeIfLive(other);
    }
  }

  /** Stale genuine carrier refuses uniformly after a table free. */
  private static void staleRefusals() {
    StableTable.StablePtr victim = StableTable.RUNTIME.mkPtr("stale-victim");
    StableTable.RUNTIME.free(victim.id);
    expectMsg("adversarial-stale-deref-refused", IllegalStateException.class,
        "stale StablePtr", () -> StablePtrOps.deRef(victim));
    expectMsg("adversarial-stale-equal-refused", IllegalStateException.class,
        "stale StablePtr", () -> StablePtrOps.equal(victim, victim));
    expectMsg("adversarial-stale-free-refused", IllegalStateException.class,
        "stale StablePtr", () -> StablePtrOps.free(victim));
    expectMsg("adversarial-stale-require-refused", IllegalStateException.class,
        "stale StablePtr", () -> StablePtrOps.requireCarrier(victim));
  }

  /** Positive/negative FFI: legacy id exchange for live ids only, no inert. */
  private static void ffiControls() {
    Object payload = new Object();
    StableTable.StablePtr live = StableTable.RUNTIME.mkPtr(payload);
    StableTable.StablePtr other = StableTable.RUNTIME.mkPtr("ffi-other");
    StableTable.StablePtr victim = StableTable.RUNTIME.mkPtr("ffi-victim");
    try {
      setFfiProfile();
      check("positive-ffi-addr-pure-deref",
          StablePtrOps.deRef(Addr.pure(live.id)) == payload);
      check("positive-ffi-long-deref",
          StablePtrOps.deRef(Long.valueOf(live.id)) == payload);
      check("positive-ffi-addr-equal-identical",
          StablePtrOps.equal(Addr.pure(live.id), live) == 1L);
      check("positive-ffi-long-equal-other",
          StablePtrOps.equal(Long.valueOf(live.id), Long.valueOf(other.id)) == 0L);
      check("positive-ffi-require-identical",
          StablePtrOps.requireCarrier(Addr.pure(live.id)) == live
              && StablePtrOps.requireCarrier(Long.valueOf(live.id)) == live);
      StablePtrOps.free(Long.valueOf(victim.id));
      check("positive-ffi-long-free", !StableTable.RUNTIME.contains(victim));

      expectMsg("adversarial-ffi-inert-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(Addr.inertWord(live.id)));
      expectMsg("adversarial-ffi-inert-free-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.free(Addr.inertWord(live.id)));
      expectMsg("adversarial-ffi-unknown-long-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(Long.valueOf(424242L)));
      expectMsg("adversarial-ffi-stale-word-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(Long.valueOf(victim.id)));
      check("adversarial-ffi-genuine-unaffected",
          StableTable.RUNTIME.contains(live) && StablePtrOps.deRef(live) == payload);
      setPureProfile();
      expectMsg("adversarial-ffi-off-addr-refused-again", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(Addr.pure(live.id)));
    } finally {
      setPureProfile();
      freeIfLive(live);
      freeIfLive(other);
      freeIfLive(victim);
    }
  }

  public static void main(String[] args) {
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    try {
      setPureProfile();
      regressionBareWordsRefusedPure();
      positivePureCarrierAndCell();
      adversarialPureRefusals();
      staleRefusals();
      ffiControls();
    } finally {
      restoreProfile(saved);
    }
    System.out.println("StableOps316Check PASS " + checks);
  }
}
