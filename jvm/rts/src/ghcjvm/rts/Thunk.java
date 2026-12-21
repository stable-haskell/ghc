// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MutableCallSite;
import java.lang.invoke.VarHandle;
import java.lang.ref.Reference;
import java.util.ArrayList;
import java.util.concurrent.atomic.AtomicLong;
import java.util.Iterator;
import java.util.List;

/**
 * An updatable thunk (Goal 0006; ADR 0013; W1.7 Hello subset; W14-1 slim,
 * W14-4 24B).
 *
 * <p>Sealed flat-capture hierarchy over a single inherited {@code slot0}
 * reference. The base class is the 0-capture shape (dynamic thunk or CAF
 * cell, distinguished by {@link #caf}); the subclasses reuse the one
 * inherited slot: {@link R1} stores its ref in {@code slot0} (no new
 * fields), {@link R2} reuses {@code slot0} for its first ref, {@link W1}
 * adds only its word, {@link W1R1} reuses {@code slot0} for its ref, and
 * {@link N} adds nothing (the general environment lives in the slot as an
 * {@link Env}). The {@code new Thunk(info)} constructor and the
 * {@code setEnv*} family keep working on the base class through the same
 * slot (recursive-let knot-tying; the compiler backend still emits them),
 * while the {@code of*} factories return the slim subclass instances.
 *
 * <p>Under {@code -XX:+UseCompactObjectHeaders} every shape is one header
 * plus four references-or-words and the CAF bit: base/CAF/{@link R1}/
 * {@link N} are 24B, {@link R2}/{@link W1}/{@link W1R1} are 32B (a
 * 50%&ndash;62.5% reduction from the 64B pre-W14-1 cell).
 *
 * <p>States are multiplexed in the single {@code stateOrPayload} reference,
 * managed by {@code STATE_OR_PAYLOAD}. Disjoint runtime types in the slot:
 * {@link #UNEVAL_SENTINEL} means {@link #UNEVALUATED}; a {@link Fiber} is an
 * uncontended {@link #BLACKHOLE} owned by that fiber with zero waiters;
 * a {@link ContendedBlackhole} is a black hole with waiters (or a test
 * claim marker, or a displaced {@link ApStack} suspension); any other
 * non-null reference (plus the torn-plant {@code null}) means
 * {@link #INDIRECTION}, with rare carrier collisions (a published
 * {@link Fiber} or {@code null}) wrapped in a private
 * {@link BoxedPayload} so unit tests round-trip losslessly.
 *
 * <p>Note [Thunk Single-Word Claim-Publish-Revert]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * R3F-4 happens-before chain (INV-RTS-004), single-word form. Since R3-4 an
 * {@link #INDIRECTION} over an {@link ApStack} can be re-claimed and
 * re-published, so a reader that acquired an old INDIRECTION may read a
 * payload written later by a different publisher. The single acquire of the
 * reference establishes happens-before with the publisher's release store
 * and sees all final/release-written fields of the value — stronger than
 * the old two-word STATE + PAYLOAD pair, because state and payload are
 * atomically one reference and can never tear. The remaining benign race is
 * <em>which</em> payload is seen: entering a stale suspension re-claims
 * (a lost CAS retries into park-or-share), never a torn object.
 *
 * <p>Protocol summary for the cross-referenced sites: claim is
 * {@code UNEVAL_SENTINEL ->} owner (plain store on the registered
 * single-carrier lane, else one {@code compareAndSet}); publish is one
 * release store ({@code setRelease}, or a release CAS on the uncontended
 * fast path) after draining waiters under {@link RtsLock#LOCK}; revert is
 * a witness CAS back to {@code UNEVAL_SENTINEL} (or to the intact
 * suspension) under the same lock with waiters woken exactly once. Every
 * reader pairs with the publisher through one {@code getAcquire}; no
 * unique live Haskell state ever rests only in Java locals or frames
 * (INV-STACK-001..005), and no CAF state rides {@code <clinit>}
 * (INV-RTS-003).
 *
 * <p>Zero-CAS single-carrier fast path (WO-NOFIB-D). While {@link
 * RtsSwitchPoints#isSingleCarrierFast()} holds — the calling thread is the
 * one registered single-capability carrier <em>and</em> both the
 * single-capability and no-pin-or-shrink speculations are still valid —
 * claim, update, and slot reads use plain field loads/stores with no
 * {@code VarHandle} barrier: on Apple Silicon every avoided
 * {@code compareAndSet} saves a {@code casal} and every avoided
 * {@code setRelease}/{@code getAcquire} saves a {@code stlr}/{@code ldar},
 * and the barrier-free shapes stay friendly to C2/Graal PEA scalar
 * replacement across lazy programs.
 *
 * <p>Soundness is by the {@code SP_SINGLE_CAPABILITY} widening discipline,
 * not by the atomicity of the fast store: the guard <em>includes the
 * carrier-thread identity</em>, so a raw test/foreign thread can never take
 * the fast branch, and {@link RtsSwitchPoints#invalidateSingleCapability()}
 * (plus every {@code SP_NO_PIN_OR_SHRINK} falsification) runs at a global
 * safepoint <em>before</em> any second capability starts, any foreign
 * callback enters on another OS thread, or any multi-threaded hammer runs.
 * The fast branch itself contains no safepoint poll, lock, or blocking call
 * between the guard read and the plain store, so a racing invalidation
 * cannot complete while the carrier is mid-branch: the plain store lands
 * before the invalidation returns, and every post-invalidation contender
 * observes it and takes the CAS fallback. Multi-threaded access without a
 * preceding invalidation is outside the contract (ADR 0013 L1–L5 assume the
 * widening discipline); the fallback single-word CAS keeps L2/L5
 * single-evaluation atomic on every non-fast path at one CAS per thunk
 * lifetime, exactly as before.
 * See Note [Thunk Single-Word Claim-Publish-Revert].
 *
 * <p>Waiters live in the {@link ContendedBlackhole}, allocated lazily on
 * first contention. Every waiter-affecting mutation (slow-path publish,
 * revert, link, unlink, drain) runs under {@link RtsLock#LOCK}, so a
 * publish can never orphan a concurrently linked waiter: the waiter list
 * survives until the publisher drains it under the same lock the parker
 * holds across link-plus-recheck (INV-RTS-004, no lost wakeup). Locked
 * slot reads use {@code getAcquire} so they pair with lock-free release
 * publishers on the fast path (INV-RTS-004). The
 * lock-free {@link #publish} fast path fires only while the slot holds the
 * bare claiming {@link Fiber}, which structurally means no
 * {@code ContendedBlackhole} was ever installed and zero waiters exist;
 * its single release CAS fails atomically if a contender installs the
 * black hole first, falling back to the locked slow path (L3).
 *
 * <p>Hello subset: black-hole waiters park through {@link Fiber#park} with
 * {@link WaitEdge.Kind#BLACK_HOLE} and wake via {@link MessageBlackHoleWake}
 * when a scheduler is attached (RC-1). BH-2: {@link #postWake} never writes
 * {@code fiber.r[0]} outside {@link RtsLock#LOCK} — park already installed
 * {@code r[0]} for {@link ReEnter}, so wake writes nothing. BH-6 re-entry
 * uses {@link EnterUpdatee}. Reclaim is out of Hello scope (BH-3); entering
 * your own black hole raises {@code <<loop>>} (LOW-1, BH-4).
 */
public sealed class Thunk implements Blocker
    permits Thunk.R1, Thunk.R2, Thunk.W1, Thunk.W1R1, Thunk.N,
        Thunk.ThunkW1, Thunk.PrimResult, Thunk.SingleEntry, Thunk.Selector {
  public static final int UNEVALUATED = 0;
  public static final int BLACKHOLE = 1;
  public static final int INDIRECTION = 2;

  private static final VarHandle STATE_OR_PAYLOAD;

  static {
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      STATE_OR_PAYLOAD =
          lookup.findVarHandle(Thunk.class, "stateOrPayload", Object.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** Queued black-hole waiter with the link-time cancel token. */
  static final class Waiter {
    final Fiber fiber;
    final WaitEdge edge;

    Waiter(Fiber fiber, WaitEdge edge) {
      this.fiber = fiber;
      this.edge = edge;
    }
  }

  /**
   * Contended black hole: the slot content once a second fiber contends
   * (link/park), once a test claims without running ({@link #tryClaimForTest}),
   * or once an {@link ApStack} suspension is re-claimed. All fields are
   * guarded by {@link RtsLock#LOCK}; the object itself is safely published
   * by the installing CAS (volatile semantics). Lazily created: the slot
   * holds a bare {@link Fiber} while uncontended, so uncontended thunks pay
   * no waiter bookkeeping at all.
   */
  private static final class ContendedBlackhole {
    /** Claiming fiber; null for a test claim marker. */
    Fiber owner;
    /**
     * Displaced suspension for an {@link ApStack} re-claim (restored by
     * {@link Thunk#revertBlackhole}); null otherwise. Never an evaluated
     * value: only suspensions need restoring, values re-run nothing.
     */
    Object displaced;
    /** Parked waiters; null until the first link. */
    List<Waiter> waiters;
    /** Staged park while {@link Fiber#park} runs, under the lock. */
    Waiter linking;
  }

  /**
   * Collision carrier: wraps a published value whose runtime type collides
   * with a slot state ({@code null}, a {@link Fiber}, or a
   * {@link ContendedBlackhole}), so observers decode it as
   * {@link #INDIRECTION} and {@link #payload()} unwraps it losslessly.
   * Real Haskell values (Con, Pap, ByteArray, RaiseClosure, ApStack, ...)
   * never collide and are stored raw.
   */
  private static final class BoxedPayload {
    final Object value;

    // See Note [Thunk Single-Word Claim-Publish-Revert].
    BoxedPayload(Object value) {
      this.value = value;
    }
  }

  /**
   * The unevaluated marker: the slot holds this singleton exactly while the
   * thunk is {@link #UNEVALUATED} with an intact captured environment.
   */
  private static final Object UNEVAL_SENTINEL = new Object();

  private static Object boxIfNeeded(Object value) {
    if (value == null
        || value == UNEVAL_SENTINEL
        || value instanceof Fiber
        || value instanceof ContendedBlackhole) {
      return new BoxedPayload(value);
    }
    return value;
  }

  /*
   * Note [B3 Thunk CAF Cold-Format Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Perf Wave B3 keeps every hot thunk/CAF method at most 325 bytes of
   * HotSpot C2 {@code FreqInlineSize} bytecode, measured from the
   * compiled class bytes by {@code PerfRtsThunkCafB3Check}. Hot entries
   * keep only their bounds checks, slot reads, and the single claim /
   * publish / revert step: every cold refusal arm (missing-lane
   * {@code IndexOutOfBoundsException} assembly, box-kind and selector
   * diagnostics, force-status faults, PAP/THUNK layout refusals,
   * link-commit conflicts, demand-hook wraps) lives in an outlined
   * private helper. Refusal messages are byte-identical to the old
   * inline shape; only code layout changed. The single-word
   * claim-publish-revert discipline, {@code VarHandle} acquire/release
   * pairing (INV-RTS-004), CAF RTS ownership with no {@code <clinit>}
   * state (INV-RTS-003), and black-hole update/wakeup semantics are
   * untouched: this slice moves string assembly and skips provably
   * empty snapshots, never a fence, a state, or a waiter transition.
   */

  /*
   * Note [W287 Single-Read Evaluated Fastpath]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Monomorphic evaluated-thunk sites used to pay for the same slot
   * observation twice: the scalar {@code payload()} overrides read the
   * slot once for their marker test and again inside
   * {@code super.payload()} (a second {@code isSingleCarrierFast} poll
   * plus, on the acquire lane, a second {@code getAcquire});
   * {@link #unwrapWhnfDeepPlain}/{@code Acquire} called
   * {@code boxedIfEvaluated}/{@code boxedIfSettled}, which re-read the
   * slot that the hop had just observed (and, on the plain lane,
   * re-polled the speculation the caller had hoisted);
   * {@link #unwrapIfCon} re-acquired a settled {@link PrimResult} it had
   * already read; and the static {@link #unwrapWhnf(Object)} dispatched
   * virtually through the base/{@code ThunkW1}/{@code PrimResult}
   * overrides (trimorphic at monomorphic sites, past C2's inline
   * profile width). Every fused shape below reads the multiplexed slot
   * exactly once per hop and decodes marker, black-hole, and payload
   * from that one snapshot.
   *
   * <p>JMM (INV-RTS-004) is preserved, not weakened: the single read is
   * still {@code getAcquire} off the single-carrier lane (or the plain
   * read under the caller's one poll on the fast lane), pairing with the
   * publisher's single release store of the marker or payload over the
   * one multiplexed word (Note [Thunk Single-Word Claim-Publish-Revert]).
   * Scalar reads ({@code boxedW1} memo, {@code boxSettled} opaque word)
   * still happen strictly after that acquire/release pairing, exactly as
   * the old re-reads ordered them; observing the first snapshot instead
   * of a possibly newer second read is the same linearizability class
   * as Note [Fused Indirection Peek]. Verdicts are identical on every
   * shape: scalar markers box only on their owning receiver, a scalar
   * shape in any other state keeps the old per-shape answer (null peek,
   * original thunk in the deep walk, original value in the Con chase),
   * and collision carriers still unwrap through {@link #unboxPayload}.
   * No safepoint, lock, or blocking call sits between the read and the
   * decode, so the single-carrier widening discipline and
   * INV-STACK-001..005 are unchanged. 100% general-purpose: the fusion
   * fires on closure shape only (INV-QUAL-006).
   * See Note [W287 Single-Read Evaluated Fastpath].
   */

  /*
   * Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * W287 fused the peeks; W289 fuses the two remaining double
   * observations on the scalar-update hot path. (1) ThunkW1/PrimResult
   * publish used to slotAcquire (one poll plus one read) and then call
   * updateW1/updatePrim, which polled and re-read the slot again before
   * the marker store; the fused publish polls once, reads once, and
   * completes from that snapshot through updateW1From/updatePrimFrom
   * (bare-Fiber witness seeded into the plain store or the release CAS;
   * every other witness takes the identical locked slow path, which
   * re-reads under RtsLock). (2) ThunkW1/PrimResult enter (and
   * PrimResult.forceLong, ThunkW1.evalW1) used to re-read via
   * super.enter on every non-marker state; they now dispatch from the
   * one snapshot they already hold (claimUnevaluated / parkWaiter /
   * enterIndirectee, whose CAS and lock rechecks absorb any concurrent
   * transition exactly as the re-read arms did). (3) The speculative
   * capture peek gains settledConPeek: one poll plus one read decoded
   * locally (Con payload, SETTLED_PRIM box, W1_EVALUATED box) with the
   * unwrapIfCon chain consulted only on a Thunk-valued first hop, so an
   * evaluated ThunkW1 capture peeks read-only instead of aborting to
   * lazy.
   *
   * <p>JMM (INV-RTS-004) is preserved, not weakened: the single read is
   * still plain under the caller's one single-carrier poll or the single
   * getAcquire pairing with the publisher's release store over the one
   * multiplexed word (Note [Thunk Single-Word Claim-Publish-Revert]);
   * scalar word stores still precede the release marker store, and
   * scalar reads still follow the acquire. Observing the first snapshot
   * instead of a possibly newer re-read is the same linearizability
   * class as Note [W287 Single-Read Evaluated Fastpath]: a lost claim
   * CAS retries through Abi.ENTER, a park rechecks under the lock, and
   * enterIndirectee still hardens both markers. No safepoint, lock, or
   * blocking call sits between any poll and its decode/store, so the
   * widening discipline and INV-STACK-001..005 are unchanged.
   * 100% general-purpose: fusion fires on closure shape only
   * (INV-QUAL-006). See Note [W289 Fused Scalar Publish-Enter and
   * Settled-Con Peek].
   */

  /**
   * Cold missing-word-lane refusal, outlined (See Note [B3 Thunk CAF
   * Cold-Format Outlining]): keeps the string assembly off the hot lane
   * accessors. Never returns normally.
   */
  private static IndexOutOfBoundsException noWordField(int i) {
    return new IndexOutOfBoundsException("thunk carries no word field " + i);
  }

  /**
   * Cold missing-reference-lane refusal, outlined (See Note [B3 Thunk
   * CAF Cold-Format Outlining]): keeps the string assembly off the hot
   * lane accessors. Never returns normally.
   */
  private static IndexOutOfBoundsException noRefField(int i) {
    return new IndexOutOfBoundsException("thunk carries no reference field " + i);
  }

  private static Object unboxPayload(Object raw) {
    return raw instanceof BoxedPayload b ? b.value : raw;
  }

  /**
   * Reduce {@code value} to weak-head normal form for publication: while the
   * value is itself an evaluated ({@link #INDIRECTION}) thunk, replace it
   * with that thunk's single-acquire payload snapshot, so the multiplexed
   * slot never points to a {@link Thunk}.
   *
   * <p>Two shapes stop the walk with the thunk kept as-is: a thunk that is
   * not an indirection (unevaluated or black-holed — still lazy or shared,
   * so the reference is the value), and an indirection over an {@link
   * ApStack} suspension (the suspension is single-entry: unwrapping it here
   * while another fiber resumes the same instance would run its one-shot
   * frames twice, so the indirection thunk is published instead and entering
   * it resumes exactly once). Every other payload (constructors, PAPs,
   * {@link RaiseClosure}, published collision carriers) is immutable and
   * freely shareable, so unwrapping converges to the same value entering
   * the thunk would return. A published {@code null} reads back as null and
   * ends the walk.
   *
   * <p>Two lane twins share this contract verbatim ({@link
   * #unwrapWhnfDeepPlain} plain reads under the caller's single-carrier
   * poll, {@link #unwrapWhnfDeepAcquire} per-hop acquires): the caller
   * ({@link #publishGeneral}) polls once and selects both the walk lane
   * and the slot lane, so the whole publish pays one speculation poll
   * (same widening discipline as Note [W44 Settled-Chase Single-Read
   * Hoist]). The W1/PrimResult arms and the stop conditions are identical
   * in both lanes. 100% general-purpose (fires on closure shape only,
   * never on a benchmark, symbol, or posture name).
   *
   * <p>Fast-lane chain walk: plain reads under the caller's poll (see above).
   */
  private static Object unwrapWhnfDeepPlain(Object value) {
    Object v = value;
    while (v instanceof Thunk t) {
      // See Note [W287 Single-Read Evaluated Fastpath]: one plain read
      // per hop under the caller's poll; the scalar markers decode from
      // that same snapshot instead of re-acquiring inside
      // boxedIfEvaluated/boxedIfSettled (which also re-polled).
      Object raw = t.stateOrPayload;
      if (raw == ThunkW1.W1_EVALUATED && t instanceof ThunkW1 w1) {
        return w1.boxedW1();
      }
      if (raw == PrimResult.SETTLED_PRIM && t instanceof PrimResult pr) {
        return pr.boxSettled();
      }
      if (t instanceof ThunkW1 || t instanceof PrimResult) {
        return v;
      }
      if (raw == UNEVAL_SENTINEL || raw instanceof Fiber || raw instanceof ContendedBlackhole) {
        return v;
      }
      Object inner = unboxPayload(raw);
      if (inner instanceof ApStack) {
        return v;
      }
      v = inner;
    }
    return v;
  }

  /** Acquire-lane twin of {@link #unwrapWhnfDeepPlain} (verdicts identical). */
  private static Object unwrapWhnfDeepAcquire(Object value) {
    Object v = value;
    while (v instanceof Thunk t) {
      // See Note [W287 Single-Read Evaluated Fastpath]: one getAcquire
      // per hop (pairing with the publisher's release store); the
      // scalar markers decode from that same snapshot, and the scalar
      // read below still happens strictly after the acquire.
      Object raw = STATE_OR_PAYLOAD.getAcquire(t);
      if (raw == ThunkW1.W1_EVALUATED && t instanceof ThunkW1 w1) {
        return w1.boxedW1();
      }
      if (raw == PrimResult.SETTLED_PRIM && t instanceof PrimResult pr) {
        return pr.boxSettled();
      }
      if (t instanceof ThunkW1 || t instanceof PrimResult) {
        return v;
      }
      if (raw == UNEVAL_SENTINEL || raw instanceof Fiber || raw instanceof ContendedBlackhole) {
        return v;
      }
      Object inner = unboxPayload(raw);
      if (inner instanceof ApStack) {
        return v;
      }
      v = inner;
    }
    return v;
  }

  static int decodeState(Object cur) {
    if (cur == UNEVAL_SENTINEL) {
      return UNEVALUATED;
    }
    if (cur instanceof Fiber || cur instanceof ContendedBlackhole) {
      return BLACKHOLE;
    }
    return INDIRECTION;
  }

  /** Entry descriptor; kind {@link Abi#THUNK}. */
  public final Info info;

  /**
   * True exactly for a static-origin (CAF) thunk cell, false for a dynamic
   * thunk. Set once at construction ({@code caf=false} by the plain
   * constructors, {@code caf=true} only via the trusted {@link #cafThunk}
   * factories); final-field safe publication covers every reader. Empty env
   * is not a discriminator: a dynamic thunk may capture nothing and a CAF
   * cell still carries this bit. Only the three integrator-owned CAF call
   * sites (the two Codegen CAF emission sites plus {@code Linker.cafCell})
   * use {@link #cafThunk}; {@link #linkHolder} stays dynamic.
   */
  public final boolean caf;

  /**
   * Multiplexed state-or-payload slot (see class javadoc). All production
   * transitions go through {@code STATE_OR_PAYLOAD}; the only plain writers
   * are the deliberate L1/Rc4 torn-publication plants.
   */
  private Object stateOrPayload;

  /**
   * The single captured-environment slot (W14-4). Three disjoint contents:
   * {@code null} (zero-capture), a thin reference (the {@link R1} shape and
   * {@code setEnvRef1} knot payloads: the one captured ref inline, no
   * array), or an {@link EnvBase} (the general shape: recursive-let
   * knot-tying, {@code setEnv*} multi-lane payloads, and {@link N} —
   * either a general {@link Env} or an array-free Wave 33C flat carrier).
   * Never an array directly, so {@code instanceof EnvBase} cleanly
   * separates the general environment from a thin ref.
   *
   * <p>This one reference is the whole W14-4 size win: it reuses the base
   * object's padding (8B header + 3 refs + 1 bit = 21B, still 24B), gives
   * {@link R1} its capture for free, and survives owner-death revert
   * (only a final non-revert {@link #publish} clears it) because it lives
   * outside the multiplexed {@code stateOrPayload} slot.
   */
  protected Object slot0;

  /**
   * General captured environment (W14-4). Allocated only for genuinely
   * multi-lane payloads; flat payloads stay thin in {@link #slot0} with no
   * allocation. Immutable after construction; the lanes follow the same
   * empty-canonicalization and clone rules the base arrays always had.
   *
   * <p>Wave 33C widens this into a sealed carrier hierarchy ({@link EnvBase}):
   * the general {@link Env} keeps the exact historical aliasing contract
   * ({@link #words()}/{@link #refs()} return the stored arrays), while the
   * five wide flat shapes ({@code (2,0)}, {@code (0,3)}, {@code (1,2)},
   * {@code (2,1)}, {@code (2,2)}) ride scalar-only carriers with zero array
   * allocation on {@code of*}/{@code setEnv*}/{@code loadEnv}. None of these
   * classes extends {@link Thunk}, so the sealed {@link Thunk} taxonomy and
   * the {@code WaveCasSlice3CausalJfrCheck} field baseline are untouched.
   */
  private abstract static sealed class EnvBase
      permits Env, EnvW2, EnvR3, EnvW1R2, EnvW2R1, EnvW2R2 {
    abstract int wordCount();

    abstract long wordAt(int i);

    /**
     * Lane snapshot for {@link Thunk#words()}. The general {@link Env}
     * returns its stored array (the historical aliasing contract); flat
     * carriers return a fresh lane copy (or the shared empty).
     */
    abstract long[] wordsCopy();

    abstract int refCount();

    abstract Object refAt(int i);

    /**
     * Lane snapshot for {@link Thunk#refs()}. The general {@link Env}
     * returns its stored array (the historical aliasing contract); flat
     * carriers return a fresh lane copy (or the shared empty).
     */
    abstract Object[] refsCopy();

    /** Zero-loop register image installation for {@link Thunk#loadEnv}. */
    abstract void loadInto(Fiber f);
  }

  private static final class Env extends EnvBase {
    final long[] words;
    final Object[] refs;

    Env(long[] words, Object[] refs) {
      this.words = words;
      this.refs = refs;
    }

    @Override
    int wordCount() {
      return words.length;
    }

    @Override
    long wordAt(int i) {
      if (i >= 0 && i < words.length) {
        return words[i];
      }
      throw noWordField(i);
    }

    @Override
    long[] wordsCopy() {
      return words;
    }

    @Override
    int refCount() {
      return refs.length;
    }

    @Override
    Object refAt(int i) {
      if (i >= 0 && i < refs.length) {
        return refs[i];
      }
      throw noRefField(i);
    }

    @Override
    Object[] refsCopy() {
      return refs;
    }

    @Override
    void loadInto(Fiber f) {
      for (int i = 0; i < words.length; i++) {
        f.w[i] = words[i];
      }
      for (int i = 0; i < refs.length; i++) {
        f.r[i] = refs[i];
      }
      if (refs.length == 0) {
        f.r[0] = null;
      }
    }
  }

  /** Wave 33C: array-free {@code (2,0)} carrier. */
  private static final class EnvW2 extends EnvBase {
    final long w0;
    final long w1;

    EnvW2(long w0, long w1) {
      this.w0 = w0;
      this.w1 = w1;
    }

    @Override
    int wordCount() {
      return 2;
    }

    @Override
    long wordAt(int i) {
      if (i == 0) {
        return w0;
      }
      if (i == 1) {
        return w1;
      }
      throw noWordField(i);
    }

    @Override
    long[] wordsCopy() {
      return new long[] {w0, w1};
    }

    @Override
    int refCount() {
      return 0;
    }

    @Override
    Object refAt(int i) {
      throw noRefField(i);
    }

    @Override
    Object[] refsCopy() {
      return EMPTY_REFS;
    }

    @Override
    void loadInto(Fiber f) {
      f.w[0] = w0;
      f.w[1] = w1;
      f.r[0] = null;
    }
  }

  /** Wave 33C: array-free {@code (0,3)} carrier. */
  private static final class EnvR3 extends EnvBase {
    final Object r0;
    final Object r1;
    final Object r2;

    EnvR3(Object r0, Object r1, Object r2) {
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
    }

    @Override
    int wordCount() {
      return 0;
    }

    @Override
    long wordAt(int i) {
      throw noWordField(i);
    }

    @Override
    long[] wordsCopy() {
      return EMPTY_WORDS;
    }

    @Override
    int refCount() {
      return 3;
    }

    @Override
    Object refAt(int i) {
      if (i == 0) {
        return r0;
      }
      if (i == 1) {
        return r1;
      }
      if (i == 2) {
        return r2;
      }
      throw noRefField(i);
    }

    @Override
    Object[] refsCopy() {
      return new Object[] {r0, r1, r2};
    }

    @Override
    void loadInto(Fiber f) {
      f.r[0] = r0;
      f.r[1] = r1;
      f.r[2] = r2;
    }
  }

  /** Wave 33C: array-free {@code (1,2)} carrier. */
  private static final class EnvW1R2 extends EnvBase {
    final long w0;
    final Object r0;
    final Object r1;

    EnvW1R2(long w0, Object r0, Object r1) {
      this.w0 = w0;
      this.r0 = r0;
      this.r1 = r1;
    }

    @Override
    int wordCount() {
      return 1;
    }

    @Override
    long wordAt(int i) {
      if (i == 0) {
        return w0;
      }
      throw noWordField(i);
    }

    @Override
    long[] wordsCopy() {
      return new long[] {w0};
    }

    @Override
    int refCount() {
      return 2;
    }

    @Override
    Object refAt(int i) {
      if (i == 0) {
        return r0;
      }
      if (i == 1) {
        return r1;
      }
      throw noRefField(i);
    }

    @Override
    Object[] refsCopy() {
      return new Object[] {r0, r1};
    }

    @Override
    void loadInto(Fiber f) {
      f.w[0] = w0;
      f.r[0] = r0;
      f.r[1] = r1;
    }
  }

  /** Wave 33C: array-free {@code (2,1)} carrier. */
  private static final class EnvW2R1 extends EnvBase {
    final long w0;
    final long w1;
    final Object r0;

    EnvW2R1(long w0, long w1, Object r0) {
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
    }

    @Override
    int wordCount() {
      return 2;
    }

    @Override
    long wordAt(int i) {
      if (i == 0) {
        return w0;
      }
      if (i == 1) {
        return w1;
      }
      throw noWordField(i);
    }

    @Override
    long[] wordsCopy() {
      return new long[] {w0, w1};
    }

    @Override
    int refCount() {
      return 1;
    }

    @Override
    Object refAt(int i) {
      if (i == 0) {
        return r0;
      }
      throw noRefField(i);
    }

    @Override
    Object[] refsCopy() {
      return new Object[] {r0};
    }

    @Override
    void loadInto(Fiber f) {
      f.w[0] = w0;
      f.w[1] = w1;
      f.r[0] = r0;
    }
  }

  /** Wave 33C: array-free {@code (2,2)} carrier. */
  private static final class EnvW2R2 extends EnvBase {
    final long w0;
    final long w1;
    final Object r0;
    final Object r1;

    EnvW2R2(long w0, long w1, Object r0, Object r1) {
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
      this.r1 = r1;
    }

    @Override
    int wordCount() {
      return 2;
    }

    @Override
    long wordAt(int i) {
      if (i == 0) {
        return w0;
      }
      if (i == 1) {
        return w1;
      }
      throw noWordField(i);
    }

    @Override
    long[] wordsCopy() {
      return new long[] {w0, w1};
    }

    @Override
    int refCount() {
      return 2;
    }

    @Override
    Object refAt(int i) {
      if (i == 0) {
        return r0;
      }
      if (i == 1) {
        return r1;
      }
      throw noRefField(i);
    }

    @Override
    Object[] refsCopy() {
      return new Object[] {r0, r1};
    }

    @Override
    void loadInto(Fiber f) {
      f.w[0] = w0;
      f.w[1] = w1;
      f.r[0] = r0;
      f.r[1] = r1;
    }
  }

  private static final long[] EMPTY_WORDS = new long[0];
  private static final Object[] EMPTY_REFS = new Object[0];

  /**
   * Wave 33C: wide flat env carrier gate ({@code -Dghcjvm.rts.wideFlatThunk},
   * default {@code true}). Read live (never folded) so mid-JVM property
   * toggles and test harnesses take effect immediately, exactly like the
   * compiler-side {@code voidUnknownIndy} gates. When disabled, every legacy
   * entry point ({@link #of}, {@link #cafThunk}, {@link #setEnv},
   * {@link #canonicalEnv}) falls back to {@code new Env(...)}.
   */
  public static boolean isWideFlatThunkEnabled() {
    return !"false".equals(System.getProperty("ghcjvm.rts.wideFlatThunk", "true"));
  }

  /**
   * Wave 33C: build the wide flat carrier for {@code (nw, nr)} when it is
   * one of the five array-free shapes, or null when the shape is small,
   * empty, or genuinely general. Reads the raw caller arrays directly:
   * words copy by value and refs are shared element-wise, exactly matching
   * what the {@link Env} array path would have retained, so no
   * canonicalization or cloning pass is needed first.
   */
  private static EnvBase wideFlatEnv(long[] w, Object[] r, int nw, int nr) {
    if (nw == 2 && nr == 0) {
      return new EnvW2(w[0], w[1]);
    }
    if (nw == 0 && nr == 3) {
      return new EnvR3(r[0], r[1], r[2]);
    }
    if (nw == 1 && nr == 2) {
      return new EnvW1R2(w[0], r[0], r[1]);
    }
    if (nw == 2 && nr == 1) {
      return new EnvW2R1(w[0], w[1], r[0]);
    }
    if (nw == 2 && nr == 2) {
      return new EnvW2R2(w[0], w[1], r[0], r[1]);
    }
    return null;
  }
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static final AtomicLong NEXT_EDGE = new AtomicLong(1L);

  public Thunk(Info info) {
    this(info, false);
  }

  public Thunk(Info info, long[] words, Object[] refs) {
    this(info, words, refs, false);
  }

  private Thunk(Info info, boolean caf) {
    if (info == null || info.kind != Abi.THUNK || info.code == null) {
      throw new IllegalArgumentException("thunk requires a THUNK Info with a Code");
    }
    this.info = info;
    this.caf = caf;
    this.slot0 = null;
    this.stateOrPayload = UNEVAL_SENTINEL;
  }

  private Thunk(Info info, long[] words, Object[] refs, boolean caf) {
    if (info == null || info.kind != Abi.THUNK || info.code == null) {
      throw new IllegalArgumentException("thunk requires a THUNK Info with a Code");
    }
    this.info = info;
    this.caf = caf;
    // W27: inlined canonicalEnv (no invokestatic inside <init>) so C2 escape
    // analysis and Graal PEA see only final-field stores. The array clones
    // below operate on the caller-owned parameter arrays (never on `this`)
    // and the array-clone intrinsic carries no global side effect, so the
    // fresh thunk still does not escape; setEnv* keeps sharing the helper.
    int nw = words == null ? 0 : words.length;
    int nr = refs == null ? 0 : refs.length;
    if (nw == 0 && nr == 0) {
      this.slot0 = null;
    } else if (nw == 0 && nr == 1) {
      this.slot0 = refs[0];
    } else {
      long[] w = nw == 0 ? EMPTY_WORDS : (FAST_RUNTIME ? words : words.clone());
      Object[] r = nr == 0 ? EMPTY_REFS : (FAST_RUNTIME ? refs : refs.clone());
      this.slot0 = new Env(w, r);
    }
    this.stateOrPayload = UNEVAL_SENTINEL;
  }

  /**
   * Canonicalize a general environment into the {@link #slot0} content
   * (W14-4): empty to {@code null}, a lone reference to itself (thin, no
   * allocation), anything wider to an {@link Env} — or, Wave 33C, to an
   * array-free {@link EnvBase} flat carrier for the {@code (2,0)}, {@code
   * (0,3)}, {@code (1,2)}, {@code (2,1)}, {@code (2,2)} shapes when {@link
   * #isWideFlatThunkEnabled} holds. Non-empty lanes keep the constructor's
   * copy rules (canonical empties, clones unless the fast runtime
   * aliases); the flat carriers read the raw lanes directly with identical
   * retained references.
   */
  private static Object canonicalEnv(long[] words, Object[] refs) {
    int nw = words == null ? 0 : words.length;
    int nr = refs == null ? 0 : refs.length;
    if (nw == 0 && nr == 0) {
      return null;
    }
    if (nw == 0 && nr == 1) {
      return refs[0];
    }
    if (isWideFlatThunkEnabled()) {
      EnvBase wide = wideFlatEnv(words, refs, nw, nr);
      if (wide != null) {
        return wide;
      }
    }
    long[] w = nw == 0 ? EMPTY_WORDS : (FAST_RUNTIME ? words : words.clone());
    Object[] r = nr == 0 ? EMPTY_REFS : (FAST_RUNTIME ? refs : refs.clone());
    return new Env(w, r);
  }

  /**
   * Trusted factory for a static-origin (CAF) thunk cell with an empty
   * captured environment. Same validation as the plain constructors;
   * sets {@link #caf} to true. Reserved for the three integrator-owned
   * CAF call sites (the two Codegen CAF emission sites plus {@code
   * Linker.cafCell}); every other caller uses the plain constructors,
   * which stay dynamic.
   */
  public static Thunk cafThunk(Info info) {
    return new Thunk(info, true);
  }

  /**
   * Trusted factory for a static-origin (CAF) thunk cell with the given
   * captured environment. Same validation and shape dispatch as {@link #of};
   * sets {@link #caf} to true. Reserved for the three integrator-owned
   * CAF call sites.
   */
  public static Thunk cafThunk(Info info, long[] words, Object[] refs) {
    return dispatchShape(info, words, refs, true);
  }

  /**
   * Dynamic-thunk factory mirroring the {@code (Info, long[], Object[])}
   * constructor. Flat shapes return the slim inline subclass instances
   * (no array allocation, no clones); the general shape returns an
   * {@link N} holding defensive copies exactly like the constructor.
   */
  public static Thunk of(Info info, long[] words, Object[] refs) {
    return dispatchShape(info, words, refs, false);
  }

  /**
   * Wave 33C: trusted environment-carrier constructor. Same validation as
   * the plain constructors; installs the prebuilt {@link EnvBase} (general
   * or array-free flat) directly into {@link #slot0} with no copy and no
   * new fields on {@link Thunk}.
   */
  Thunk(Info info, EnvBase env, boolean caf) {
    if (info == null || info.kind != Abi.THUNK || info.code == null) {
      throw new IllegalArgumentException("thunk requires a THUNK Info with a Code");
    }
    this.info = info;
    this.caf = caf;
    this.slot0 = env;
    this.stateOrPayload = UNEVAL_SENTINEL;
  }

  private static Thunk dispatchShape(Info info, long[] words, Object[] refs, boolean caf) {
    int nw = words == null ? 0 : words.length;
    int nr = refs == null ? 0 : refs.length;
    if (nw == 0 && nr == 0) {
      return new Thunk(info, caf);
    } else if (nw == 0 && nr == 1) {
      return new R1(info, refs[0], caf);
    } else if (nw == 0 && nr == 2) {
      return new R2(info, refs[0], refs[1], caf);
    } else if (nw == 1 && nr == 0) {
      return new W1(info, words[0], caf);
    } else if (nw == 1 && nr == 1) {
      return new W1R1(info, words[0], refs[0], caf);
    } else {
      // Wave 33C: the five wide flat shapes keep returning an N (so
      // `t instanceof Thunk.N` holds 100%) with an array-free carrier.
      if (isWideFlatThunkEnabled()) {
        EnvBase wide = wideFlatEnv(words, refs, nw, nr);
        if (wide != null) {
          return new N(info, wide, caf);
        }
      }
      return new N(info, words, refs, caf);
    }
  }

  /** Zero-capture dynamic thunk (shares the canonical empty lanes). */
  public static Thunk of0(Info info) {
    return new Thunk(info, false);
  }

  /** Single-reference-capture dynamic thunk. */
  public static Thunk ofRef1(Info info, Object r0) {
    return new R1(info, r0, false);
  }

  /** Two-reference-capture dynamic thunk. */
  public static Thunk ofRef2(Info info, Object r0, Object r1) {
    return new R2(info, r0, r1, false);
  }

  /** Single-word-capture dynamic thunk. */
  public static Thunk ofWord1(Info info, long w0) {
    return new W1(info, w0, false);
  }

  /** One-word plus one-reference capture dynamic thunk. */
  public static Thunk ofWord1Ref1(Info info, long w0, Object r0) {
    return new W1R1(info, w0, r0, false);
  }

  /**
   * Wave 33C: two-word-capture dynamic thunk. Array-free: the lanes ride an
   * {@link EnvW2} scalar carrier inside an {@link N} (so {@code t instanceof
   * Thunk.N} holds), with the same {@code THUNK Info} validation as {@link
   * #ofWord1Ref1}.
   */
  public static Thunk ofWord2(Info info, long w0, long w1) {
    return new N(info, new EnvW2(w0, w1), false);
  }

  /**
   * Wave 33C: three-reference-capture dynamic thunk. Array-free: the lanes
   * ride an {@link EnvR3} scalar carrier inside an {@link N}, with the same
   * validation as {@link #ofWord1Ref1}.
   */
  public static Thunk ofRef3(Info info, Object r0, Object r1, Object r2) {
    return new N(info, new EnvR3(r0, r1, r2), false);
  }

  /**
   * Wave 33C: one-word plus two-reference capture dynamic thunk.
   * Array-free: the lanes ride an {@link EnvW1R2} scalar carrier inside an
   * {@link N}, with the same validation as {@link #ofWord1Ref1}.
   */
  public static Thunk ofWord1Ref2(Info info, long w0, Object r0, Object r1) {
    return new N(info, new EnvW1R2(w0, r0, r1), false);
  }

  /**
   * Wave 33C: two-word plus one-reference capture dynamic thunk.
   * Array-free: the lanes ride an {@link EnvW2R1} scalar carrier inside an
   * {@link N}, with the same validation as {@link #ofWord1Ref1}.
   */
  public static Thunk ofWord2Ref1(Info info, long w0, long w1, Object r0) {
    return new N(info, new EnvW2R1(w0, w1, r0), false);
  }

  /**
   * Wave 33C: two-word plus two-reference capture dynamic thunk.
   * Array-free: the lanes ride an {@link EnvW2R2} scalar carrier inside an
   * {@link N}, with the same validation as {@link #ofWord1Ref1}.
   */
  public static Thunk ofWord2Ref2(Info info, long w0, long w1, Object r0, Object r1) {
    return new N(info, new EnvW2R2(w0, w1, r0, r1), false);
  }

  /**
   * Wave 22A (ISO-03): non-updating {@code "single-entry"} thunks. The
   * compiler gate {@code -Dghcjvm.codegen.singleEntryThunk} defaults to
   * true (kill switch sets false). The RTS object itself needs no gate:
   * {@link SingleEntry} instances are only allocated when the compiler
   * lowering proves single-use, so legacy bytecode never names this
   * shape.
   */
  private static final boolean FAST_SINGLE_ENTRY_ON = FAST_RUNTIME
      && Boolean.parseBoolean(System.getProperty("ghcjvm.codegen.singleEntryThunk", "true"));
  private static final boolean FAST_SELECTOR_ON = FAST_RUNTIME
      && Boolean.parseBoolean(System.getProperty("ghcjvm.codegen.selectorThunk", "true"))
      && Boolean.parseBoolean(System.getProperty("ghcjvm.rts.selectorThunk", "true"));

  public static boolean isSingleEntryEnabled() {
    return FAST_SINGLE_ENTRY_ON
        || Boolean.parseBoolean(System.getProperty("ghcjvm.codegen.singleEntryThunk", "true"));
  }

  /**
   * Wave 22A (ISO-03): RTS {@code Selector} graph shortening. Both gates
   * ({@code -Dghcjvm.codegen.selectorThunk} for compiler emission and
   * {@code -Dghcjvm.rts.selectorThunk} for runtime shortening) default to
   * true, so either {@code -D...=false} kills the feature.
   */
  public static boolean isSelectorShorteningEnabled() {
    return FAST_SELECTOR_ON
        || (Boolean.parseBoolean(System.getProperty("ghcjvm.codegen.selectorThunk", "true"))
            && Boolean.parseBoolean(System.getProperty("ghcjvm.rts.selectorThunk", "true")));
  }

  /**
   * Selector-thunk factory (Wave 22A promotion of ISO-03). When shortening
   * is disabled this returns a plain legacy {@link R1} thunk holding
   * {@code target}, so killed-switch bytecode and direct calls behave
   * exactly like the legacy path. When enabled it returns a {@link
   * Selector} with an eager WHNF peek: a target that is already an
   * evaluated {@link Con} (or a published indirection over one)
   * publishes the projected field immediately, without frames.
   */
  public static Thunk selector(Info info, Object target, int fieldIndex) {
    if (!isSelectorShorteningEnabled()) {
      return ofRef1(info, target);
    }
    return new Selector(info, target, fieldIndex);
  }

  /*
   * Note [Stingy Selector Peek Outline]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Wave 41-01 outline (iso-w41-01 promotion follow-up). The stingy
   * allocation-site selector peek used to be emitted inline at every
   * eligible `let` site (`unwrapIfCon` + `instanceof` + tag/field
   * extraction + fallback allocation, 60+ bytes per callsite), bloating
   * hot caller methods past HotSpot C2's `FreqInlineSize=325B` cliff
   * (notably `higher-order-pap:fusion`, +7% while the iso was `-7.26%`
   * elsewhere). The emitter now calls one of the two tiny static helpers
   * below instead (push args + one `INVOKESTATIC`, ~12-18 bytes per
   * callsite), keeping the caller compact; the helper body is shared
   * out-of-line and cold unless C2 elects to inline it when hot.
   *
   * Both helpers preserve 100% of the inline semantics (see Note [Stingy
   * Allocation-Site Selector Peeking] in `Codegen`): the peek is read-only
   * (`unwrapIfCon`, never forcing, so unevaluated targets ride through
   * untouched, C-02); a wrong-tag `Con` (e.g. `Nothing` under a `Just`
   * selector), a blackholed/claimed target, or a non-`Con` scrutinee
   * misses and falls back lazily, never raising at `let` time and never
   * mis-extracting (C-01). A `null` projected field is treated as a miss
   * (fail-safe lazy fallback, never a published null). All reads are the
   * same acquire/immutable-`Con` loads as the inline fast path
   * (INV-RTS-004 intact).
   */

  /**
   * Wave 41-01 outline: single-constructor stingy selector peek with an
   * integrated lazy fallback. Returns the projected field when the target
   * already evaluates to a {@link Con} carrying the reference lane, else
   * the exact legacy {@link #selector(Info, Object, int)} allocation (no
   * tag check: proven-exhaustive 1-alt selectors project exactly like the
   * flag-off compilation). Never throws for a well-formed lane index;
   * never returns null. See Note [Stingy Selector Peek Outline].
   */
  public static Object selectorPeekSingle(Info info, Object target, int fieldIndex) {
    Object u = unwrapIfCon(target);
    if (u instanceof Con c && fieldIndex >= 0 && fieldIndex < c.refCount()) {
      Object f = c.ref(fieldIndex);
      if (f != null) {
        return f;
      }
    }
    return selector(info, target, fieldIndex);
  }

  /**
   * Wave 41-01 outline: multi-constructor (partial record selector) stingy
   * peek. Returns the projected field when the target already evaluates to
   * a {@link Con} whose {@link Con#info} is the expected constructor and
   * which carries the reference lane, else null (the caller allocates the
   * standard general lazy thunk on the miss path, never a {@link Selector}
   * and never throwing at `let` time). A null {@code expectedCon} skips
   * the identity check. See Note [Stingy Selector Peek Outline].
   */
  public static Object selectorPeek(Object target, int fieldIndex, Info expectedCon) {
    Object u = unwrapIfCon(target);
    if (!(u instanceof Con c)) {
      return null;
    }
    if (expectedCon != null && c.info != expectedCon) {
      return null;
    }
    if (fieldIndex < 0 || fieldIndex >= c.refCount()) {
      return null;
    }
    return c.ref(fieldIndex);
  }

  /** Zero-capture non-updating single-entry thunk. */
  public static Thunk singleEntryOf0(Info info) {
    return new SingleEntry(info);
  }

  /** Single-reference non-updating single-entry thunk. */
  public static Thunk singleEntryOfRef1(Info info, Object r0) {
    SingleEntry t = new SingleEntry(info);
    t.slot0 = r0;
    return t;
  }

  /** Two-reference non-updating single-entry thunk. */
  public static Thunk singleEntryOfRef2(Info info, Object r0, Object r1) {
    return new SingleEntry.R2(info, r0, r1);
  }

  /** Three-reference non-updating single-entry thunk. */
  public static Thunk singleEntryOfRef3(Info info, Object r0, Object r1, Object r2) {
    return new SingleEntry.R3(info, r0, r1, r2);
  }

  /** Single-word non-updating single-entry thunk. */
  public static Thunk singleEntryOfWord1(Info info, long w0) {
    return new SingleEntry.W1(info, w0);
  }

  /** Two-word non-updating single-entry thunk. */
  public static Thunk singleEntryOfWord2(Info info, long w0, long w1) {
    return new SingleEntry.W2(info, w0, w1);
  }

  /** One-word plus one-reference non-updating single-entry thunk. */
  public static Thunk singleEntryOfWord1Ref1(Info info, long w0, Object r0) {
    return new SingleEntry.W1R1(info, w0, r0);
  }

  /** One-word plus two-reference non-updating single-entry thunk. */
  public static Thunk singleEntryOfWord1Ref2(Info info, long w0, Object r0, Object r1) {
    return new SingleEntry.W1R2(info, w0, r0, r1);
  }

  /** Two-word plus one-reference non-updating single-entry thunk. */
  public static Thunk singleEntryOfWord2Ref1(Info info, long w0, long w1, Object r0) {
    return new SingleEntry.W2R1(info, w0, w1, r0);
  }

  /** Two-word plus two-reference non-updating single-entry thunk. */
  public static Thunk singleEntryOfWord2Ref2(Info info, long w0, long w1, Object r0, Object r1) {
    return new SingleEntry.W2R2(info, w0, w1, r0, r1);
  }

  /**
   * General non-updating single-entry thunk. Flat shapes dispatch through
   * the flat factories above (zero {@link Env} allocation, never cloned);
   * wider shapes keep the general {@link SingleEntry} environment, which
   * canonicalizes exactly like the legacy constructors.
   */
  public static Thunk singleEntry(Info info, long[] words, Object[] refs) {
    int nw = words == null ? 0 : words.length;
    int nr = refs == null ? 0 : refs.length;
    if (nw == 0 && nr == 0) {
      return new SingleEntry(info);
    } else if (nw == 0 && nr == 1) {
      return singleEntryOfRef1(info, refs[0]);
    } else if (nw == 0 && nr == 2) {
      return singleEntryOfRef2(info, refs[0], refs[1]);
    } else if (nw == 0 && nr == 3) {
      return singleEntryOfRef3(info, refs[0], refs[1], refs[2]);
    } else if (nw == 1 && nr == 0) {
      return singleEntryOfWord1(info, words[0]);
    } else if (nw == 2 && nr == 0) {
      return singleEntryOfWord2(info, words[0], words[1]);
    } else if (nw == 1 && nr == 1) {
      return singleEntryOfWord1Ref1(info, words[0], refs[0]);
    } else if (nw == 1 && nr == 2) {
      return singleEntryOfWord1Ref2(info, words[0], refs[0], refs[1]);
    } else if (nw == 2 && nr == 1) {
      return singleEntryOfWord2Ref1(info, words[0], words[1], refs[0]);
    } else if (nw == 2 && nr == 2) {
      return singleEntryOfWord2Ref2(info, words[0], words[1], refs[0], refs[1]);
    } else {
      return new SingleEntry(info, words, refs);
    }
  }

  /** True exactly for a static-origin (CAF) thunk cell. */
  public boolean isCaf() {
    return caf;
  }

  /**
   * Allocate a link-time indirection holder for an intra-module constructor
   * cycle member (X-statics XS-OD-2; ADR 0012 §7 amendment). The holder is
   * unpublished: the linker publishes it to the member's built {@link Con}
   * with {@link #publish} before any block runs, on the linking thread, so
   * the {@link #UNEVALUATED} and {@link #BLACKHOLE} states are unreachable
   * afterwards and {@code ENTER} resolves it without running user code. The
   * synthetic {@link #HOLDER_INFO} (identity-compared) marks holders for the
   * identity primops; holders are never registered in {@link CafRegistry}.
   */
  public static Thunk linkHolder() {
    return new Thunk(HOLDER_INFO);
  }

  /** True exactly for a {@link #linkHolder} holder, by synthetic info identity. */
  public static boolean isLinkHolder(Object value) {
    return value instanceof Thunk t && t.info == HOLDER_INFO;
  }

  /**
   * TOUCH-TT-1: the {@code touch#} reachability fence (JLS 12.6.1).
   * Keeps {@code ref} strongly reachable at least until this call
   * executes, in program order — the specified JVM counterpart of native
   * {@code touch#} (no code, {@code ReadWriteEffect} keeps the call
   * ordered). Hosted here because {@code Thunk} is on the Loader RTS
   * allowlist while generated code cannot name {@code
   * java.lang.ref.Reference} directly; the fence itself runs inside the
   * RTS package. A null edge is a silent no-op; the method never runs
   * user code and never throws. Required before any finalizer / {@code
   * mkWeak#} / ForeignPtr-finaliser work.
   */
  public static void touch(Object ref) {
    Reference.reachabilityFence(ref);
  }

  /**
   * Resolve a link holder to its published constructor for pointer identity
   * (X-statics XS-OD-3, shared by every identity comparison under XS-OD-4:
   * {@code reallyUnsafePtrEquality#} and the CAS primops). Stable names
   * chase settled indirections with their own IND loop in
   * {@code StableTable.mkName} (native {@code removeIndirections}), which
   * subsumes this one-step helper for published holders.
   * Returns the acquired {@link #INDIRECTION} payload when {@code value} is
   * a published holder, otherwise {@code value} unchanged: ordinary thunks
   * (never entered, never resolved), unpublished holders, and every
   * non-thunk pass through untouched, so {@code sameMutVar#} semantics
   * cannot change.
   */
  public static Object derefLinkHolder(Object value) {
    if (value instanceof Thunk t && t.info == HOLDER_INFO) {
      Object p = t.unwrapWhnfOrNull();
      return p != null ? p : value;
    }
    return value;
  }

  /** Synthetic holder entry; faults with a named message if it ever runs (XR-6). */
  private static final class HolderCode extends Code {
    private HolderCode() {}

    private static final HolderCode CODE = new HolderCode();

    @Override
    public int run(int label, Fiber f) {
      return f.fault("link holder entered before publish");
    }

    @Override
    public Info info(int label) {
      return HOLDER_INFO;
    }
  }

  private static final Info HOLDER_INFO = Info.thunk(HolderCode.CODE, 0, "<link-holder>");

  // ------------------------------------------------------------------
  // Sealed flat-capture subclasses (W14-1, W14-4 slot0). Each reuses the
  // single inherited {@link #slot0}: R1 stores its ref there (no new
  // fields), R2/W1R1 reuse it for their first ref, W1 adds only its word,
  // N adds nothing. The observable environment ({@link #refs()},
  // {@link #refAt}, ...) is gated on the slot: once {@link #publish}
  // stores the final value the slot leaves BLACKHOLE and the lanes report
  // empty, matching the cleared base slot. Pre-publication (UNEVALUATED
  // or BLACKHOLE) the inline fields are live.
  // ------------------------------------------------------------------

  /**
   * Single-reference-capture thunk. Slimmest non-empty shape: its ref is
   * the inherited {@link #slot0}, no new fields, no arrays (24B).
   */
  public static final class R1 extends Thunk {
    /** Dynamic single-reference thunk for direct instantiation or factories. */
    public R1(Info info, Object r0) {
      this(info, r0, false);
    }

    R1(Info info, Object r0, boolean caf) {
      super(info, caf);
      this.slot0 = r0;
    }

    private boolean envLive() {
      // See Note [W287 Single-Read Evaluated Fastpath]: one slot load
      // decoded locally instead of two slotPlain() reads per call.
      Object s = slotPlain();
      return !(s instanceof BoxedPayload) && decodeState(s) != INDIRECTION;
    }

    @Override
    public int refCount() {
      return envLive() ? 1 : 0;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object refAt(int i) {
      if (envLive() && i == 0) {
        return slot0;
      }
      throw noRefField(i);
    }

    @Override
    public long wordAt(int i) {
      throw noWordField(i);
    }

    @Override
    public Object[] refs() {
      return envLive() ? new Object[] {slot0} : EMPTY_REFS;
    }

    @Override
    public long[] words() {
      return EMPTY_WORDS;
    }

    @Override
    void loadEnv(Fiber f) {
      f.r[0] = slot0;
    }

    @Override
    void clearEnv() {
      slot0 = null;
    }

    @Override
    public void setEnvRef1(Object r0) {
      requireUnclaimed();
      this.slot0 = r0;
    }

    @Override
    public void setEnv(long[] words, Object[] refs) {
      requireUnclaimed();
      int nw = words == null ? 0 : words.length;
      int nr = refs == null ? 0 : refs.length;
      if (nw == 0 && nr == 1) {
        this.slot0 = refs[0];
        return;
      }
      throw new IllegalStateException(
          "factory-sealed R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef2(Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1(long w0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref1(long w0, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2(long w0, long w1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef3(Object r0, Object r1, Object r2) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref2(long w0, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref1(long w0, long w1, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref2(long w0, long w1, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R1 thunk cannot change shape; allocate via new Thunk");
    }
  }

  /** Two-reference-capture thunk (32B: {@link #slot0} plus one ref). */
  public static final class R2 extends Thunk {
    Object r1;

    /** Dynamic two-reference thunk for direct instantiation or factories. */
    public R2(Info info, Object r0, Object r1) {
      this(info, r0, r1, false);
    }

    R2(Info info, Object r0, Object r1, boolean caf) {
      super(info, caf);
      this.slot0 = r0;
      this.r1 = r1;
    }

    private boolean envLive() {
      // See Note [W287 Single-Read Evaluated Fastpath]: one slot load
      // decoded locally instead of two slotPlain() reads per call.
      Object s = slotPlain();
      return !(s instanceof BoxedPayload) && decodeState(s) != INDIRECTION;
    }

    @Override
    public int refCount() {
      return envLive() ? 2 : 0;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object refAt(int i) {
      if (envLive()) {
        if (i == 0) {
          return slot0;
        }
        if (i == 1) {
          return r1;
        }
      }
      throw noRefField(i);
    }

    @Override
    public long wordAt(int i) {
      throw noWordField(i);
    }

    @Override
    public Object[] refs() {
      return envLive() ? new Object[] {slot0, r1} : EMPTY_REFS;
    }

    @Override
    public long[] words() {
      return EMPTY_WORDS;
    }

    @Override
    void loadEnv(Fiber f) {
      f.r[0] = slot0;
      f.r[1] = r1;
    }

    @Override
    void clearEnv() {
      slot0 = null;
      r1 = null;
    }

    @Override
    public void setEnvRef2(Object r0, Object r1) {
      requireUnclaimed();
      this.slot0 = r0;
      this.r1 = r1;
    }

    @Override
    public void setEnv(long[] words, Object[] refs) {
      requireUnclaimed();
      int nw = words == null ? 0 : words.length;
      int nr = refs == null ? 0 : refs.length;
      if (nw == 0 && nr == 2) {
        this.slot0 = refs[0];
        this.r1 = refs[1];
        return;
      }
      throw new IllegalStateException(
          "factory-sealed R2 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef1(Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R2 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1(long w0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R2 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref1(long w0, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R2 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2(long w0, long w1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R2 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef3(Object r0, Object r1, Object r2) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R2 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref2(long w0, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R2 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref1(long w0, long w1, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R2 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref2(long w0, long w1, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed R2 thunk cannot change shape; allocate via new Thunk");
    }
  }

  /** Single-word-capture thunk (32B: {@link #slot0} is null, one word). */
  public static final class W1 extends Thunk {
    long w0;

    /** Dynamic single-word thunk for direct instantiation or factories. */
    public W1(Info info, long w0) {
      this(info, w0, false);
    }

    W1(Info info, long w0, boolean caf) {
      super(info, caf);
      this.w0 = w0;
    }

    private boolean envLive() {
      // See Note [W287 Single-Read Evaluated Fastpath]: one slot load
      // decoded locally instead of two slotPlain() reads per call.
      Object s = slotPlain();
      return !(s instanceof BoxedPayload) && decodeState(s) != INDIRECTION;
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public int wordCount() {
      return envLive() ? 1 : 0;
    }

    @Override
    public Object refAt(int i) {
      throw noRefField(i);
    }

    @Override
    public long wordAt(int i) {
      if (envLive() && i == 0) {
        return w0;
      }
      throw noWordField(i);
    }

    @Override
    public Object[] refs() {
      return EMPTY_REFS;
    }

    @Override
    public long[] words() {
      return envLive() ? new long[] {w0} : EMPTY_WORDS;
    }

    @Override
    void loadEnv(Fiber f) {
      f.w[0] = w0;
      f.r[0] = null;
    }

    @Override
    void clearEnv() {
      w0 = 0L;
    }

    @Override
    public void setEnvWord1(long w0) {
      requireUnclaimed();
      this.w0 = w0;
    }

    @Override
    public void setEnv(long[] words, Object[] refs) {
      requireUnclaimed();
      int nw = words == null ? 0 : words.length;
      int nr = refs == null ? 0 : refs.length;
      if (nw == 1 && nr == 0) {
        this.w0 = words[0];
        return;
      }
      throw new IllegalStateException(
          "factory-sealed W1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef1(Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef2(Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref1(long w0, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2(long w0, long w1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef3(Object r0, Object r1, Object r2) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref2(long w0, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref1(long w0, long w1, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref2(long w0, long w1, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1 thunk cannot change shape; allocate via new Thunk");
    }
  }

  /** One-word plus one-reference capture thunk. */
  public static final class W1R1 extends Thunk {
    long w0;

    /** Dynamic one-word one-reference thunk for direct instantiation or factories. */
    public W1R1(Info info, long w0, Object r0) {
      this(info, w0, r0, false);
    }

    W1R1(Info info, long w0, Object r0, boolean caf) {
      super(info, caf);
      this.w0 = w0;
      this.slot0 = r0;
    }

    private boolean envLive() {
      // See Note [W287 Single-Read Evaluated Fastpath]: one slot load
      // decoded locally instead of two slotPlain() reads per call.
      Object s = slotPlain();
      return !(s instanceof BoxedPayload) && decodeState(s) != INDIRECTION;
    }

    @Override
    public int refCount() {
      return envLive() ? 1 : 0;
    }

    @Override
    public int wordCount() {
      return envLive() ? 1 : 0;
    }

    @Override
    public Object refAt(int i) {
      if (envLive() && i == 0) {
        return slot0;
      }
      throw noRefField(i);
    }

    @Override
    public long wordAt(int i) {
      if (envLive() && i == 0) {
        return w0;
      }
      throw noWordField(i);
    }

    @Override
    public Object[] refs() {
      return envLive() ? new Object[] {slot0} : EMPTY_REFS;
    }

    @Override
    public long[] words() {
      return envLive() ? new long[] {w0} : EMPTY_WORDS;
    }

    @Override
    void loadEnv(Fiber f) {
      f.w[0] = w0;
      f.r[0] = slot0;
    }

    @Override
    void clearEnv() {
      w0 = 0L;
      slot0 = null;
    }

    @Override
    public void setEnvWord1Ref1(long w0, Object r0) {
      requireUnclaimed();
      this.w0 = w0;
      this.slot0 = r0;
    }

    @Override
    public void setEnv(long[] words, Object[] refs) {
      requireUnclaimed();
      int nw = words == null ? 0 : words.length;
      int nr = refs == null ? 0 : refs.length;
      if (nw == 1 && nr == 1) {
        this.w0 = words[0];
        this.slot0 = refs[0];
        return;
      }
      throw new IllegalStateException(
          "factory-sealed W1R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef1(Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef2(Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1(long w0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2(long w0, long w1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef3(Object r0, Object r1, Object r2) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref2(long w0, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref1(long w0, long w1, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1R1 thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref2(long w0, long w1, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed W1R1 thunk cannot change shape; allocate via new Thunk");
    }
  }

  /**
   * General-shape thunk (24B): carries the environment in the inherited
   * {@link #slot0} as an {@link Env}, adding no fields of its own. The
   * marker subclass exists so the sealed taxonomy is complete and so
   * generated code can one day instantiate the general shape directly
   * ({@code new Thunk$N}); {@link #of} with a non-flat environment
   * returns this shape.
   */
  public static final class N extends Thunk {
    /** Dynamic general-shape thunk for direct instantiation or factories. */
    public N(Info info, long[] words, Object[] refs) {
      this(info, words, refs, false);
    }

    N(Info info, long[] words, Object[] refs, boolean caf) {
      super(info, words, refs, caf);
    }

    /**
     * Wave 33C: dynamic wide-flat-shape thunk over a prebuilt {@link EnvBase}
     * carrier. Adds no fields; {@code t instanceof Thunk.N} holds exactly
     * like the array-carried general shape.
     */
    N(Info info, EnvBase env, boolean caf) {
      super(info, env, caf);
    }
  }

  // ------------------------------------------------------------------
  // Wave 41B: unboxed primitive-result thunks (TODO.md Wave 41 Phase 1).
  // ------------------------------------------------------------------

  /**
   * Unboxed primitive-result thunk: a 100% general-purpose {@link Thunk}
   * specialization for statically scalar-returning thunks ({@code Int#},
   * {@code Word#}, {@code Char#}, {@code Double#}, {@code Float#} bit
   * patterns packed into one primitive {@code long}).
   *
   * <p>Note [ThunkW1 Unboxed Scalar Result and JMM Ordering]
   *
   * <p>The single-word multiplexed slot stays the single source of truth:
   * {@code UNEVAL_SENTINEL} is {@link #UNEVALUATED}, a {@link Fiber} or
   * {@link ContendedBlackhole} is {@link #BLACKHOLE}, and the evaluated
   * state is the slot holding the private {@link #W1_EVALUATED} singleton
   * with the result in the plain {@link #w1Val} field. Reusing the slot
   * keeps state and payload atomically one reference (never torn, R3F-4)
   * and every inherited L1-L6 path (claim CAS, waiter park/wake,
   * {@code <<loop>>} self-detection, owner-death revert) works unchanged.
   *
   * <p>Update ordering: {@code w1Val} is stored plain BEFORE the marker
   * store (See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering]).
   * The multi-cap marker store is {@code setRelease},
   * which carries the plain word to any reader whose acquire-load sees
   * the marker (JLS 17.4 release/acquire transitivity). The
   * single-carrier lane stores both plain while {@link
   * RtsSwitchPoints#isSingleCarrierFast} holds, matching the base-class
   * zero-CAS lane: the guard includes the carrier-thread identity, so a
   * foreign thread always falls back to CAS. Readers load the slot with
   * {@link #slotAcquire} and read {@code w1Val} only after observing the
   * marker, so the word is never torn and never stale.
   *
   * <p>Zero allocation on the update path: {@link #updateW1} creates no
   * objects (the marker is a process-global singleton, waiter drains reuse
   * the base-class locked path). Polymorphic readers ({@link #enter},
   * {@link #payload}) box lazily through one memoized canonical box built
   * with {@link #boxInfo}, so lifted consumers observe a stable
   * {@code Con.W1}. A second {@code updateW1}, a non-scalar publish, or a
   * read before evaluation fails closed with {@link IllegalStateException}.
   */
  public static final class ThunkW1 extends Thunk {
    /**
     * Evaluated-state marker. Internal sentinel, never exposed as a value:
     * every generic reader ({@link #enter}, {@link #payload}, {@link
     * #unwrapWhnfOrNull}) boxes through the owning thunk instead.
     * See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    private static final Object W1_EVALUATED = new Object();

    /** Canonical lifted box constructor, e.g. the {@code Int#} box info. */
    private final Info boxInfo;
    /**
     * Unboxed 64-bit result. Plain field; release/acquire-piggybacked on
     * the slot marker store/load (see the class Note).
     */
    private long w1Val;
    /**
     * Memoized canonical box. Written once under {@link RtsLock#LOCK},
     * read volatile; competing boxers converge under the lock.
     */
    private volatile Object w1Box;

    /** Dynamic scalar thunk with an empty captured environment. */
    public ThunkW1(Info info, Info boxInfo) {
      this(info, boxInfo, false);
    }

    ThunkW1(Info info, Info boxInfo, boolean caf) {
      super(info, caf);
      this.boxInfo = checkedBoxInfo(boxInfo);
    }

    /** Dynamic scalar thunk with the given captured environment. */
    public ThunkW1(Info info, long[] words, Object[] refs, Info boxInfo) {
      this(info, words, refs, boxInfo, false);
    }

    ThunkW1(Info info, long[] words, Object[] refs, Info boxInfo, boolean caf) {
      super(info, words, refs, caf);
      this.boxInfo = checkedBoxInfo(boxInfo);
    }

    private static Info checkedBoxInfo(Info boxInfo) {
      if (boxInfo == null) {
        throw new IllegalArgumentException("ThunkW1 requires a box Info");
      }
      if (boxInfo.kind != Abi.CONSTRUCTOR) {
        throw boxKindMismatch(boxInfo.kind);
      }
      return boxInfo;
    }

    /**
     * Cold box-kind refusal, outlined (See Note [B3 Thunk CAF
     * Cold-Format Outlining]). Never returns normally.
     */
    private static IllegalArgumentException boxKindMismatch(int kind) {
      return new IllegalArgumentException(
          "ThunkW1 box Info must be a constructor, got kind " + kind);
    }

    /** Dynamic scalar thunk with an empty captured environment. */
    public static ThunkW1 ofW1(Info info, Info boxInfo) {
      return new ThunkW1(info, boxInfo, false);
    }

    /** Dynamic scalar thunk with the given captured environment. */
    public static ThunkW1 ofW1(Info info, long[] words, Object[] refs, Info boxInfo) {
      return new ThunkW1(info, words, refs, boxInfo, false);
    }

    /** Static-origin (CAF) scalar thunk cell, empty environment. */
    public static ThunkW1 cafW1(Info info, Info boxInfo) {
      return new ThunkW1(info, boxInfo, true);
    }

    /** Static-origin (CAF) scalar thunk cell with the given environment. */
    public static ThunkW1 cafW1(Info info, long[] words, Object[] refs, Info boxInfo) {
      return new ThunkW1(info, words, refs, boxInfo, true);
    }

    /**
     * True exactly when this thunk holds an evaluated scalar (single
     * acquire). See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    public boolean isW1Evaluated() {
      return slotAcquire() == W1_EVALUATED;
    }

    /**
     * The unboxed result. Fails closed with {@link IllegalStateException}
     * unless evaluated: there is no sentinel word (every {@code long} is a
     * valid scalar), so an unready read throws instead of guessing.
     * See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    public long readW1IfEvaluated() {
      if (slotAcquire() != W1_EVALUATED) {
        throw new IllegalStateException("ThunkW1 read before evaluation");
      }
      return w1Val;
    }

    /**
     * Memoized canonical box for polymorphic readers. The first boxer
     * allocates once under {@link RtsLock#LOCK}; every later reader shares
     * the same instance. Package-private for the slot-walking helpers.
     * See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    Con.W1 boxedW1() {
      Object b = w1Box;
      if (b == null) {
        synchronized (RtsLock.LOCK) {
          b = w1Box;
          if (b == null) {
            b = new Con.W1(boxInfo, w1Val);
            w1Box = b;
          }
        }
      }
      return (Con.W1) b;
    }

    /**
     * The canonical box when evaluated, else null. Used by {@link
     * #unwrapWhnfDeepPlain} so an outer thunk never observes the marker.
     * See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    Object boxedIfEvaluated() {
      return slotAcquire() == W1_EVALUATED ? boxedW1() : null;
    }

    /**
     * Unboxed entry for scalar consumers: an evaluated thunk deposits the
     * word in {@code f.w[0]} and returns {@link Abi#RETURN} with zero
     * allocation; otherwise this is the exact inherited protocol (claim
     * and run the body on {@link #UNEVALUATED}, park on a black hole,
     * share or raise a published suspension/raise exactly like {@link
     * #enter}). {@code f.r[0]} is untouched on the fast path.
     * See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    public int evalW1(Fiber f) {
      // See Note [W290 Fused Enter Claim and Settled-Peek Chain]: one
      // poll + one read; the claim arm reuses snapshot+lane.
      boolean fast = RtsSwitchPoints.isSingleCarrierFast();
      Object cur = fast ? slotPlain() : STATE_OR_PAYLOAD.getAcquire(this);
      if (cur == W1_EVALUATED) {
        f.w[0] = w1Val;
        return Abi.RETURN;
      }
      if (cur == UNEVAL_SENTINEL) {
        return claimUnevaluatedFrom(f, cur, fast);
      }
      if (cur instanceof Fiber || cur instanceof ContendedBlackhole) {
        return parkWaiter(f);
      }
      // See Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]:
      // the indirection arm enters from the one snapshot above instead
      // of re-reading through super.enter (marker-hardened inside).
      return enterIndirectee(f, cur);
    }

    /**
     * Complete this thunk with the unboxed scalar {@code v}. The caller
     * must own the blackhole claim; anything else (unevaluated, already
     * evaluated, raised) fails closed with {@link IllegalStateException}.
     *
     * <p>Zero allocation and zero fresh reference edges: one plain
     * {@code w1Val} store followed by the single marker store (plain on
     * the single-carrier lane, {@code setRelease} otherwise), waiter
     * drain/wake under {@link RtsLock#LOCK} exactly like the base-class
     * slow publish, and the captured environment released for GC.
     * See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    public void updateW1(long v) {
      // See Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]:
      // one poll plus one read, shared with the fused publish below.
      if (RtsSwitchPoints.isSingleCarrierFast()) {
        updateW1From(v, slotPlain(), true);
        return;
      }
      updateW1From(v, STATE_OR_PAYLOAD.getAcquire(this), false);
    }

    /**
     * Marker completion seeded with an already-read slot snapshot (See
     * Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]): the
     * bare-{@link Fiber} witness takes the plain store on the fast lane
     * or the release CAS on the acquire lane; every other snapshot takes
     * the identical locked slow path (which re-reads under the lock).
     */
    private void updateW1From(long v, Object cur, boolean fast) {
      if (cur instanceof Fiber) {
        w1Val = v;
        if (fast) {
          // Plain store: identical to the base-class zero-CAS lane (a field
          // store would not compile from this static nested subclass, so
          // the plain VarHandle mode is used instead — same semantics).
          STATE_OR_PAYLOAD.set(this, W1_EVALUATED);
          clearEnv();
          return;
        }
        if (STATE_OR_PAYLOAD.compareAndSet(this, cur, W1_EVALUATED)) {
          clearEnv();
          return;
        }
      }
      slowUpdateW1(v);
    }

    /** Locked {@link #updateW1} slow path: contended publish or refusal. */
    private void slowUpdateW1(long v) {
      synchronized (RtsLock.LOCK) {
        Object cur = STATE_OR_PAYLOAD.getAcquire(this);
        if (cur == W1_EVALUATED) {
          throw new IllegalStateException("updateW1 on evaluated ThunkW1");
        }
        if (!(cur instanceof Fiber) && !(cur instanceof ContendedBlackhole)) {
          throw new IllegalStateException("updateW1 without a blackhole claim");
        }
        w1Val = v;
        List<Waiter> ws = drainWaitersLocked();
        STATE_OR_PAYLOAD.setRelease(this, W1_EVALUATED);
        clearEnv();
        if (ws != null) {
          for (Waiter w : ws) {
            postWake(w);
          }
        }
      }
    }

    /**
     * Polymorphic entry: an evaluated thunk returns the memoized canonical
     * box in {@code f.r[0]} (ADR 0013 L1 sharing for lifted consumers);
     * every other state runs the exact inherited machine. A concurrent
     * {@link #updateW1} that lands between this read and the re-read inside
     * {@code super.enter} is funneled through the marker-hardened {@link
     * #enterIndirectee}, so the marker never escapes.
     * See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    @Override
    public int enter(Fiber f) {
      // See Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]:
      // one snapshot decoded locally (marker, claim, park, indirection)
      // instead of a second poll+read inside super.enter on every
      // non-marker entry; claim CAS / park recheck absorb races.
      // See Note [W290 Fused Enter Claim and Settled-Peek Chain]: one
      // poll + one read; the claim arm reuses snapshot+lane.
      boolean fast = RtsSwitchPoints.isSingleCarrierFast();
      Object cur = fast ? slotPlain() : STATE_OR_PAYLOAD.getAcquire(this);
      if (cur == W1_EVALUATED) {
        f.r[0] = boxedW1();
        return Abi.RETURN;
      }
      if (cur == UNEVAL_SENTINEL) {
        return claimUnevaluatedFrom(f, cur, fast);
      }
      if (cur instanceof Fiber || cur instanceof ContendedBlackhole) {
        return parkWaiter(f);
      }
      return enterIndirectee(f, cur);
    }

    /**
     * The evaluated value for generic observers: the memoized canonical
     * box once evaluated, else the inherited (null) answer.
     * See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    @Override
    public Object payload() {
      // See Note [W287 Single-Read Evaluated Fastpath]: one slotAcquire
      // (one poll, one acquire pairing with the marker release store);
      // the non-marker lane decodes the same snapshot via
      // unboxIfIndirect instead of re-reading through super.payload().
      Object cur = slotAcquire();
      if (cur == W1_EVALUATED) {
        return boxedW1();
      }
      return unboxIfIndirect(cur);
    }

    // See Note [W285 Flattened WHNF Peek] on the base method.
    @Override
    public Object unwrapWhnfOrNull() {
      Object cur = slotAcquire();
      if (cur == W1_EVALUATED) {
        return boxedW1();
      }
      if (cur == UNEVAL_SENTINEL || cur instanceof Fiber || cur instanceof ContendedBlackhole) {
        return null;
      }
      return unboxPayload(cur);
    }

    /**
     * Update-frame completion for scalar bodies. A {@code Con.W1} result
     * completes unboxed through {@link #updateW1} (scalar bodies may either
     * call {@code updateW1} directly and leave the canonical box in
     * {@code r0}, or just return the box); an already-published thunk
     * shares idempotently; {@link RaiseClosure} and {@link ApStack}
     * completions keep the inherited semantics; anything else (including
     * {@code null} or a non-scalar box) fails closed.
     * See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
     */
    @Override
    public void publish(Object value) {
      // See Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]:
      // one poll plus one read completes the scalar arm through
      // updateW1From instead of re-polling/re-reading inside updateW1.
      boolean fast = RtsSwitchPoints.isSingleCarrierFast();
      Object cur = fast ? slotPlain() : STATE_OR_PAYLOAD.getAcquire(this);
      if (cur == W1_EVALUATED) {
        if (value instanceof Con.W1 w && w.w0 != w1Val) {
          throw new IllegalStateException("ThunkW1 double publish with a different word");
        }
        return;
      }
      if (value instanceof Con.W1 w) {
        updateW1From(w.w0, cur, fast);
        return;
      }
      if (value instanceof RaiseClosure || value instanceof ApStack) {
        super.publish(value);
        return;
      }
      throw new IllegalStateException(
          "ThunkW1 requires a scalar result, got "
              + (value == null ? "null" : value.getClass().getName()));
    }
  }

  // ------------------------------------------------------------------
  // Wave 41-02 (iso-w41-02): PrimResult unboxed scalar-result thunks.
  // ------------------------------------------------------------------

  /**
   * Unboxed scalar-result thunk: a 100% general-purpose {@link Thunk}
   * specialization for statically scalar-returning thunks ({@code Int}/
   * {@code Word}/{@code Char} and {@code Int64#}/{@code Addr#}-offset bit
   * patterns, {@code Double}/{@code Float} via {@code
   * doubleToRawLongBits} / {@code floatToRawIntBits}) packed into one
   * primitive {@code long val}.
   *
   * <p>Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering]
   *
   * <p>Exact 32-byte layout under {@code -XX:+UseCompactObjectHeaders}.
   * The base {@link Thunk} is 24 B (8 B compact header plus {@code info} /
   * {@code stateOrPayload} / {@code slot0} at 4 B each plus the {@code caf}
   * bit). {@code PrimResult} adds exactly one {@code long} ({@code val},
   * 8 B) and one {@code byte} ({@code capShape}) for 30 B, padded to 32 B
   * with 2 B slack. The inherited {@code slot0} doubles as the pre-publish
   * {@code capR0} carrier, so no extra reference field is permitted (the
   * PRD figure lists {@code capR0} as a separate 4 B field but omits the
   * inherited {@code slot0} it reuses; the implemented sum is 8 + 4 + 4 +
   * 4 + 8 + 1 + 1 = 30, padded to 32 B). Any added field overflows the 2 B
   * slack to 40 B and re-introduces the reference write barrier the shape
   * exists to delete. There is deliberately no per-instance box cache
   * (unlike {@link ThunkW1#boxedW1}): polymorphic boxes are minted fresh
   * per {@link #enter} through {@link Info#boxPrim} ({@code INTLIKE} /
   * {@code CHARLIKE} still hit the 0 B static caches), and {@code
   * resultConInfo} / {@code primBoxKind} live on the static {@link Info}
   * descriptor (0 B per heap instance).
   *
   * <p>Capture discipline without {@code Env} regression: before {@link
   * #SETTLED_PRIM} is published, {@code val} holds up to 1 captured word
   * and {@code slot0} holds up to 1 captured ref (cleared to {@code null}
   * on publish for INV-HEAP-002) — so {@code (1,0)} and {@code (1,1)}
   * captures allocate zero {@code Env} / {@code long[]}. When {@code nw >
   * 1 || nr > 1}, {@code slot0} holds the shared {@link Env} carrier
   * (same {@code FAST_RUNTIME} clone rules as {@link #canonicalEnv}). The
   * {@code capShape} byte records which interpretation is live, so a null
   * captured ref stays distinguishable from an empty capture. {@code val}
   * is overwritten with the result bits only immediately before the
   * {@code SETTLED_PRIM} publication, after evaluation has succeeded and
   * can never revert to {@link #UNEVALUATED}. If async {@code throwTo}
   * interrupts evaluation, the {@link ApStack} written to {@code
   * stateOrPayload} owns resumption, so {@code val} / {@code slot0} remain
   * safe and unreadable (capture words live in the thunk, resumption lives
   * in {@code ApStack} — never aliased).
   *
   * <p>JMM ordering (ADR 0013 L1-L6). {@code val} is accessed exclusively
   * via {@code VAL_VH}: {@code setOpaque} before the {@code setRelease} /
   * CAS publication of {@code SETTLED_PRIM}, {@code getOpaque} after an
   * acquire that observed {@code SETTLED_PRIM}. The chain is 100%
   * data-race-free (JLS 17.4.5 happens-before: {@code setOpaque(val)}
   * -hb {@code setRelease}/CAS({@code SETTLED_PRIM}) -hb {@code
   * getAcquire}({@code SETTLED_PRIM}) -hb {@code getOpaque(val)}), closes
   * the JLS 17.7 64-bit word-tearing loophole, and emits zero extra
   * instructions on {@code aarch64} and {@code x86_64} ({@code getOpaque} /
   * {@code setOpaque} compile to plain {@code ldr} / {@code str}). The
   * single-carrier lane is gated on {@link
   * RtsSwitchPoints#isSingleCarrierFast} (carrier-thread identity
   * included, ADR 0013 sections A4/C1; plain store per Amendment P1, same
   * as the base-class zero-CAS lane and {@link ThunkW1#updateW1}) — a
   * foreign or test OS thread always falls back to CAS. Multi-carrier
   * uncontended publish writes {@code val} before the release CAS;
   * contended publish / drain / revert run under {@link RtsLock} (L3/L4)
   * exactly like the base class, and {@link #revertBlackhole} is inherited
   * unchanged (witness-CAS under the lock, waiters woken, no permanent
   * black hole), so {@code throwTo} and synchronous unwinds revert fully.
   *
   * <p>Polymorphic discipline: {@link #enter}, {@link #payload}, {@link
   * #unwrapWhnfOrNull} (base), {@link #enterIndirectee} (base), {@link
   * #unwrapIfCon}, and {@link #unwrapWhnfDeepPlain} box on demand through the
   * owning thunk via {@link Info#boxPrim} — {@code SETTLED_PRIM} never
   * escapes as a value, and a {@link ThunkUpdate} frame observing a {@code
   * PrimResult} always sees a {@code Con}. A second {@link #updatePrim}, a
   * non-scalar publish, or a read before evaluation fails closed with
   * {@link IllegalStateException}.
   *
   * <p>No dispatch collision: this is a distinct final class from {@link
   * W1} (the 1-word-capture shape, which keeps working unchanged), and
   * there is deliberately no separate double carrier — {@code Double} /
   * {@code Float} share {@code val} via raw-bits conversion, so a single
   * {@code PrimResult} receiver consumes only one C2 type-profile entry.
   */
  public static final class PrimResult extends Thunk {
    /**
     * Evaluated-state marker. Internal sentinel, never exposed as a value:
     * every generic reader boxes through the owning thunk.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    private static final Object SETTLED_PRIM = new Object();

    /** {@code VarHandle} for the unboxed result/capture word. */
    private static final VarHandle VAL_VH;

    static {
      try {
        VAL_VH = MethodHandles.lookup().findVarHandle(PrimResult.class, "val", long.class);
      } catch (ReflectiveOperationException e) {
        throw new ExceptionInInitializerError(e);
      }
    }

    /** Capture shape: empty environment. */
    private static final byte SHAPE_EMPTY = 0;
    /** Capture shape: 1 captured word in {@code val}. */
    private static final byte SHAPE_W1 = 1;
    /** Capture shape: 1 captured ref in {@code slot0}. */
    private static final byte SHAPE_R1 = 2;
    /** Capture shape: 1 captured word plus 1 captured ref. */
    private static final byte SHAPE_W1R1 = 3;
    /** Capture shape: shared {@link Env} carrier in {@code slot0}. */
    private static final byte SHAPE_ENV = 4;

    /**
     * Unboxed 64-bit result. Pre-publish this holds the captured word (or
     * is unused); post-publish it holds the result bits. Accessed only via
     * {@code VAL_VH} after publication (see the class Note); plain stores
     * at construction / {@code setEnv} time before the thunk is published.
     */
    private long val;

    /**
     * Which capture interpretation of {@code val} / {@code slot0} is live
     * (one of the {@code SHAPE_*} constants). Cleared to {@code
     * SHAPE_EMPTY} by {@link #clearEnv} on final publish. The single byte
     * fits the 2 B layout slack, keeping the shape at exactly 32 B (see
     * the class Note).
     */
    private byte capShape;

    /** Dynamic scalar thunk with an empty captured environment. */
    public PrimResult(Info info) {
      this(info, false);
    }

    PrimResult(Info info, boolean caf) {
      super(info, caf);
      this.capShape = SHAPE_EMPTY;
    }

    /** Dynamic scalar thunk capturing one word. */
    public PrimResult(Info info, long w0) {
      this(info, w0, false);
    }

    PrimResult(Info info, long w0, boolean caf) {
      super(info, caf);
      this.val = w0;
      this.capShape = SHAPE_W1;
    }

    /** Dynamic scalar thunk capturing one reference. */
    public PrimResult(Info info, Object r0) {
      this(info, r0, false);
    }

    PrimResult(Info info, Object r0, boolean caf) {
      super(info, caf);
      this.slot0 = r0;
      this.capShape = SHAPE_R1;
    }

    /** Dynamic scalar thunk capturing one word and one reference. */
    public PrimResult(Info info, long w0, Object r0) {
      this(info, w0, r0, false);
    }

    PrimResult(Info info, long w0, Object r0, boolean caf) {
      super(info, caf);
      this.val = w0;
      this.slot0 = r0;
      this.capShape = SHAPE_W1R1;
    }

    /**
     * Dynamic scalar thunk with the given captured environment: flat for
     * {@code nw <= 1 && nr <= 1} (zero allocation), the shared {@link Env}
     * carrier otherwise.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    public PrimResult(Info info, long[] words, Object[] refs) {
      this(info, words, refs, false);
    }

    PrimResult(Info info, long[] words, Object[] refs, boolean caf) {
      super(info, caf);
      installEnv(words, refs);
    }

    /**
     * Shared flat-or-{@link Env} capture installer for the general
     * constructor and {@link #setEnv}. Pre-publication only.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    private void installEnv(long[] words, Object[] refs) {
      int nw = words == null ? 0 : words.length;
      int nr = refs == null ? 0 : refs.length;
      if (nw == 0 && nr == 0) {
        this.capShape = SHAPE_EMPTY;
      } else if (nw == 1 && nr == 0) {
        this.val = words[0];
        this.capShape = SHAPE_W1;
      } else if (nw == 0 && nr == 1) {
        this.slot0 = refs[0];
        this.capShape = SHAPE_R1;
      } else if (nw == 1 && nr == 1) {
        this.val = words[0];
        this.slot0 = refs[0];
        this.capShape = SHAPE_W1R1;
      } else {
        this.slot0 = canonicalEnv(words, refs);
        this.capShape = SHAPE_ENV;
      }
    }

    /** Dynamic scalar thunk with an empty captured environment. */
    public static PrimResult of(Info info) {
      return new PrimResult(info, false);
    }

    /** Dynamic scalar thunk capturing one word. */
    public static PrimResult ofWord1(Info info, long w0) {
      return new PrimResult(info, w0, false);
    }

    /** Dynamic scalar thunk capturing one reference. */
    public static PrimResult ofRef1(Info info, Object r0) {
      return new PrimResult(info, r0, false);
    }

    /** Dynamic scalar thunk capturing one word and one reference. */
    public static PrimResult ofWord1Ref1(Info info, long w0, Object r0) {
      return new PrimResult(info, w0, r0, false);
    }

    /** Dynamic scalar thunk with the given captured environment. */
    public static PrimResult of(Info info, long[] words, Object[] refs) {
      return new PrimResult(info, words, refs, false);
    }

    /** Static-origin (CAF) scalar thunk cell, empty environment. */
    public static PrimResult caf(Info info) {
      return new PrimResult(info, true);
    }

    /** Static-origin (CAF) scalar thunk cell capturing one word. */
    public static PrimResult cafWord1(Info info, long w0) {
      return new PrimResult(info, w0, true);
    }

    /** Static-origin (CAF) scalar thunk cell capturing one reference. */
    public static PrimResult cafRef1(Info info, Object r0) {
      return new PrimResult(info, r0, true);
    }

    /** Static-origin (CAF) scalar thunk cell capturing one word and one reference. */
    public static PrimResult cafWord1Ref1(Info info, long w0, Object r0) {
      return new PrimResult(info, w0, r0, true);
    }

    /** Static-origin (CAF) scalar thunk cell with the given environment. */
    public static PrimResult caf(Info info, long[] words, Object[] refs) {
      return new PrimResult(info, words, refs, true);
    }

    /**
     * True exactly when this thunk holds an evaluated scalar (single
     * acquire).
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    public boolean isPrimEvaluated() {
      return slotAcquire() == SETTLED_PRIM;
    }

    /**
     * The unboxed result. Fails closed with {@link IllegalStateException}
     * unless evaluated: there is no sentinel word (every {@code long} is a
     * valid scalar), so an unready read throws instead of guessing.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    public long readPrimIfEvaluated() {
      if (slotAcquire() != SETTLED_PRIM) {
        throw new IllegalStateException("PrimResult read before evaluation");
      }
      return (long) VAL_VH.getOpaque(this);
    }

    /**
     * The on-demand lifted box for the settled result. Only valid once
     * evaluated (callers establish {@code slotAcquire() == SETTLED_PRIM}
     * first); boxes through {@link Info#boxPrim}, minting a fresh {@link
     * Con.W1} per call for the direct lanes without caching any reference
     * on the thunk.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    Con boxSettled() {
      return info.boxPrim((long) VAL_VH.getOpaque(this));
    }

    /**
     * The on-demand box when evaluated, else null. Used by {@link
     * #unwrapWhnfDeepPlain}, {@link #unwrapIfCon}, and {@link
     * #unwrapIfConChain} so an outer thunk never observes the marker.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    Con boxedIfSettled() {
      return slotAcquire() == SETTLED_PRIM ? boxSettled() : null;
    }

    /**
     * Monomorphic scalar force site: an evaluated thunk returns the raw
     * bits with zero {@code Con} allocation and zero G1GC reference
     * card-table barriers; otherwise this runs the exact inherited claim
     * machine through {@link #enter} and extracts the word from the
     * returned box. A claimed-but-incomplete evaluation (the {@code
     * CONTINUE} claim won here, the body still to run), a park ({@code
     * BLOCK}), or a raise ({@code RAISE}) fails closed with {@link
     * IllegalStateException} naming the dispatcher status the caller must
     * drive to completion — a bare {@code long} return cannot carry the
     * machine's suspension protocol.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    public long forceLong(Fiber f) {
      // See Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]:
      // non-settled states dispatch from this one snapshot instead of
      // re-reading through enter -> super.enter (two extra polls/reads).
      // See Note [W290 Fused Enter Claim and Settled-Peek Chain]: one
      // poll + one read; the claim arm reuses snapshot+lane.
      boolean fast = RtsSwitchPoints.isSingleCarrierFast();
      Object cur = fast ? slotPlain() : STATE_OR_PAYLOAD.getAcquire(this);
      if (cur == SETTLED_PRIM) {
        return (long) VAL_VH.getOpaque(this);
      }
      int st;
      if (cur == UNEVAL_SENTINEL) {
        st = claimUnevaluatedFrom(f, cur, fast);
      } else if (cur instanceof Fiber || cur instanceof ContendedBlackhole) {
        st = parkWaiter(f);
      } else {
        st = enterIndirectee(f, cur);
      }
      if (st == Abi.RETURN && f.r[0] instanceof Con.W1 w) {
        return w.w0;
      }
      throw forceLongIncomplete(st);
    }

    /**
     * Cold incomplete-force refusal, outlined (See Note [B3 Thunk CAF
     * Cold-Format Outlining]): keeps the status assembly off the hot
     * scalar force entry. Never returns normally.
     */
    private static IllegalStateException forceLongIncomplete(int st) {
      return new IllegalStateException(
          "PrimResult.forceLong requires dispatcher completion, status=" + st);
    }

    /**
     * Complete this thunk with the unboxed scalar {@code bits}. The caller
     * must own the blackhole claim; anything else (unevaluated, already
     * evaluated, raised) fails closed with {@link IllegalStateException}.
     *
     * <p>Zero allocation and zero fresh reference edges: one {@code
     * VAL_VH.setOpaque} store followed by the single marker store (plain
     * on the single-carrier lane, release CAS otherwise), waiter
     * drain/wake under {@link RtsLock#LOCK} exactly like the base-class
     * slow publish, and the captured environment released for GC.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    public void updatePrim(long bits) {
      // See Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]:
      // one poll plus one read, shared with the fused publish below.
      if (RtsSwitchPoints.isSingleCarrierFast()) {
        updatePrimFrom(bits, slotPlain(), true);
        return;
      }
      updatePrimFrom(bits, STATE_OR_PAYLOAD.getAcquire(this), false);
    }

    /**
     * Marker completion seeded with an already-read slot snapshot (See
     * Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]): the
     * bare-{@link Fiber} witness takes the plain store on the fast lane
     * or the release CAS on the acquire lane; every other snapshot takes
     * the identical locked slow path (which re-reads under the lock).
     */
    private void updatePrimFrom(long bits, Object cur, boolean fast) {
      if (cur instanceof Fiber) {
        VAL_VH.setOpaque(this, bits);
        if (fast) {
          // Plain store: identical to the base-class zero-CAS lane (a field
          // store would not compile from this static nested subclass, so
          // the plain VarHandle mode is used instead — same semantics).
          STATE_OR_PAYLOAD.set(this, SETTLED_PRIM);
          clearEnv();
          return;
        }
        if (STATE_OR_PAYLOAD.compareAndSet(this, cur, SETTLED_PRIM)) {
          clearEnv();
          return;
        }
      }
      slowUpdatePrim(bits);
    }

    /** Locked {@link #updatePrim} slow path: contended publish or refusal. */
    private void slowUpdatePrim(long bits) {
      synchronized (RtsLock.LOCK) {
        Object cur = STATE_OR_PAYLOAD.getAcquire(this);
        if (cur == SETTLED_PRIM) {
          throw new IllegalStateException("updatePrim on evaluated PrimResult");
        }
        if (!(cur instanceof Fiber) && !(cur instanceof ContendedBlackhole)) {
          throw new IllegalStateException("updatePrim without a blackhole claim");
        }
        VAL_VH.setOpaque(this, bits);
        List<Waiter> ws = drainWaitersLocked();
        STATE_OR_PAYLOAD.setRelease(this, SETTLED_PRIM);
        clearEnv();
        if (ws != null) {
          for (Waiter w : ws) {
            postWake(w);
          }
        }
      }
    }

    /**
     * Polymorphic entry: an evaluated thunk returns the on-demand box in
     * {@code f.r[0]} (ADR 0013 L1 sharing for lifted consumers, minted
     * fresh per call through {@link Info#boxPrim} — never the private
     * marker); every other state runs the exact inherited machine. A
     * concurrent {@link #updatePrim} that lands between this read and the
     * re-read inside {@code super.enter} is funneled through the
     * marker-hardened {@link #enterIndirectee}, so the marker never escapes.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    @Override
    public int enter(Fiber f) {
      // See Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]:
      // one snapshot decoded locally (marker, claim, park, indirection)
      // instead of a second poll+read inside super.enter on every
      // non-marker entry; a concurrent updatePrim landing after this
      // read is absorbed by the claim CAS / park recheck, and the
      // marker-hardened enterIndirectee never leaks the marker.
      // See Note [W290 Fused Enter Claim and Settled-Peek Chain]: one
      // poll + one read; the claim arm reuses snapshot+lane.
      boolean fast = RtsSwitchPoints.isSingleCarrierFast();
      Object cur = fast ? slotPlain() : STATE_OR_PAYLOAD.getAcquire(this);
      if (cur == SETTLED_PRIM) {
        f.r[0] = boxSettled();
        return Abi.RETURN;
      }
      if (cur == UNEVAL_SENTINEL) {
        return claimUnevaluatedFrom(f, cur, fast);
      }
      if (cur instanceof Fiber || cur instanceof ContendedBlackhole) {
        return parkWaiter(f);
      }
      return enterIndirectee(f, cur);
    }

    /**
     * The evaluated value for generic observers: the on-demand box once
     * evaluated, else the inherited (null) answer.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    @Override
    public Object payload() {
      // See Note [W287 Single-Read Evaluated Fastpath]: one slotAcquire
      // (one poll, one acquire pairing with the marker release store);
      // the non-marker lane decodes the same snapshot via
      // unboxIfIndirect instead of re-reading through super.payload().
      Object cur = slotAcquire();
      if (cur == SETTLED_PRIM) {
        return boxSettled();
      }
      return unboxIfIndirect(cur);
    }

    // See Note [W285 Flattened WHNF Peek] on the base method.
    @Override
    public Object unwrapWhnfOrNull() {
      Object cur = slotAcquire();
      if (cur == SETTLED_PRIM) {
        return boxSettled();
      }
      if (cur == UNEVAL_SENTINEL || cur instanceof Fiber || cur instanceof ContendedBlackhole) {
        return null;
      }
      return unboxPayload(cur);
    }

    /**
     * Update-frame completion for scalar bodies. A {@code Con.W1} result
     * completes unboxed through {@link #updatePrim} (scalar bodies may
     * either call {@code updatePrim} directly and leave the canonical box
     * in {@code r0}, or just return the box); an already-published thunk
     * shares idempotently; {@link RaiseClosure} and {@link ApStack}
     * completions keep the inherited semantics; anything else (including
     * {@code null} or a non-scalar box) fails closed.
     * See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
     */
    @Override
    public void publish(Object value) {
      // See Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]:
      // one poll plus one read completes the scalar arm through
      // updatePrimFrom instead of re-polling/re-reading inside updatePrim.
      boolean fast = RtsSwitchPoints.isSingleCarrierFast();
      Object cur = fast ? slotPlain() : STATE_OR_PAYLOAD.getAcquire(this);
      if (cur == SETTLED_PRIM) {
        if (value instanceof Con.W1 w && w.w0 != (long) VAL_VH.getOpaque(this)) {
          throw new IllegalStateException("PrimResult double publish with a different word");
        }
        return;
      }
      if (value instanceof Con.W1 w) {
        updatePrimFrom(w.w0, cur, fast);
        return;
      }
      if (value instanceof RaiseClosure || value instanceof ApStack) {
        super.publish(value);
        return;
      }
      throw new IllegalStateException(
          "PrimResult requires a scalar result, got "
              + (value == null ? "null" : value.getClass().getName()));
    }

    private boolean envLive() {
      // See Note [W287 Single-Read Evaluated Fastpath]: one slot load
      // decoded locally instead of two slotPlain() reads per call.
      Object s = slotPlain();
      return !(s instanceof BoxedPayload) && decodeState(s) != INDIRECTION;
    }

    private boolean hasWordLane() {
      return capShape == SHAPE_W1 || capShape == SHAPE_W1R1;
    }

    private boolean hasRefLane() {
      return capShape == SHAPE_R1 || capShape == SHAPE_W1R1;
    }

    @Override
    public int refCount() {
      if (!envLive()) {
        return 0;
      }
      Object s = slot0;
      if (s instanceof EnvBase eb) {
        return eb.refCount();
      }
      return hasRefLane() ? 1 : 0;
    }

    @Override
    public int wordCount() {
      if (!envLive()) {
        return 0;
      }
      Object s = slot0;
      if (s instanceof EnvBase eb) {
        return eb.wordCount();
      }
      return hasWordLane() ? 1 : 0;
    }

    @Override
    public Object refAt(int i) {
      if (envLive()) {
        Object s = slot0;
        if (s instanceof EnvBase eb) {
          return eb.refAt(i);
        }
        if (hasRefLane() && i == 0) {
          return s;
        }
      }
      throw noRefField(i);
    }

    @Override
    public long wordAt(int i) {
      if (envLive()) {
        Object s = slot0;
        if (s instanceof EnvBase eb) {
          return eb.wordAt(i);
        }
        if (hasWordLane() && i == 0) {
          return val;
        }
      }
      throw noWordField(i);
    }

    @Override
    public Object[] refs() {
      if (!envLive()) {
        return EMPTY_REFS;
      }
      Object s = slot0;
      if (s instanceof EnvBase eb) {
        return eb.refsCopy();
      }
      return hasRefLane() ? new Object[] {s} : EMPTY_REFS;
    }

    @Override
    public long[] words() {
      if (!envLive()) {
        return EMPTY_WORDS;
      }
      Object s = slot0;
      if (s instanceof EnvBase eb) {
        return eb.wordsCopy();
      }
      return hasWordLane() ? new long[] {val} : EMPTY_WORDS;
    }

    @Override
    void loadEnv(Fiber f) {
      Object s = slot0;
      if (s instanceof EnvBase eb) {
        eb.loadInto(f);
        return;
      }
      if (hasWordLane()) {
        f.w[0] = val;
      }
      f.r[0] = hasRefLane() ? s : null;
    }

    @Override
    void clearEnv() {
      slot0 = null;
      capShape = SHAPE_EMPTY;
    }

    @Override
    public void setEnv(long[] words, Object[] refs) {
      requireUnclaimed();
      installEnv(words, refs);
    }

    @Override
    public void setEnvWord1(long w0) {
      requireUnclaimed();
      this.val = w0;
      this.slot0 = null;
      this.capShape = SHAPE_W1;
    }

    @Override
    public void setEnvRef1(Object r0) {
      requireUnclaimed();
      this.slot0 = r0;
      this.capShape = SHAPE_R1;
    }

    @Override
    public void setEnvWord1Ref1(long w0, Object r0) {
      requireUnclaimed();
      this.val = w0;
      this.slot0 = r0;
      this.capShape = SHAPE_W1R1;
    }

    @Override
    public void setEnvRef2(Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed PrimResult thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2(long w0, long w1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed PrimResult thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef3(Object r0, Object r1, Object r2) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed PrimResult thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref2(long w0, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed PrimResult thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref1(long w0, long w1, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed PrimResult thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref2(long w0, long w1, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed PrimResult thunk cannot change shape; allocate via new Thunk");
    }
  }

  // ------------------------------------------------------------------
  // Wave 22A (ISO-03 promotion): Selector graph shortening +
  // non-updating SingleEntry. Proven halves of the isolated experiment,
  // enabled by default, with -D kill switches (see the gates above).
  // ------------------------------------------------------------------

  /**
   * Chase settled indirections to the value they publish (ADR 0013 L1):
   * while {@code o} is a {@link Thunk} whose multiplexed slot is an
   * evaluated indirection, replace it with that thunk's single-acquire
   * payload snapshot. Stops at constructors, PAPs, unevaluated or
   * black-holed thunks, and suspensions. Preserves the RTS WHNF
   * invariant: the result is a {@link Con} exactly when the chain
   * settles on one, so shortening a {@link Selector} to an unevaluated
   * projected field keeps the field wrapped (never a raw thunk published
   * as an indirection payload).
   */
  /*
   * Note [W44 Settled-Chase Single-Read Hoist]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The old shape read the multiplexed slot twice per hop (`stateAcquire`
   * then `payload`: two `isSingleCarrierFast` polls plus two slot reads)
   * and could return a newer snapshot from the second read. The fused
   * shape below polls the single-carrier speculation once per call and
   * then chases hops with one slot read each: on the fast lane the hops
   * are plain reads, otherwise one `getAcquire` each. The chase between
   * the poll and the last hop contains no safepoint, lock, or blocking
   * call, so a racing `invalidateSingleCapability` cannot complete
   * mid-chase (same widening discipline as the single-read fast path in
   * the class javadoc); every post-invalidation contender observes the
   * chase's reads and takes the CAS fallback. Returning the first
   * published snapshot instead of a possibly-newer second read is the
   * same linearizability class (ADR 0013 L6 last-writer-wins: any
   * published value is a valid share); the torn-plant `null` still
   * re-acquires once, mirroring the old second read exactly. Markers
   * (`W1_EVALUATED`, `SETTLED_PRIM`) ride through untouched, exactly as
   * the old `payload()` passthrough returned them. 100% general-purpose:
   * no benchmark, symbol, or posture special-casing (INV-QUAL-006).
   */
  static Object unwrapSettled(Object o) {
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      while (o instanceof Thunk t) {
        Object cur = t.stateOrPayload;
        if (cur == null) {
          cur = STATE_OR_PAYLOAD.getAcquire(t);
        }
        if (cur == UNEVAL_SENTINEL || cur instanceof Fiber || cur instanceof ContendedBlackhole) {
          return o;
        }
        o = unboxPayload(cur);
      }
      return o;
    }
    while (o instanceof Thunk t) {
      Object cur = STATE_OR_PAYLOAD.getAcquire(t);
      if (cur == UNEVAL_SENTINEL || cur instanceof Fiber || cur instanceof ContendedBlackhole) {
        return o;
      }
      o = unboxPayload(cur);
    }
    return o;
  }

  /**
   * Unwrap the WHNF constructor behind {@code o}: a {@link Con} directly,
   * or the settled payload of a published {@link Thunk} indirection over
   * a {@link Con} (including a settled {@link Selector} or a chained
   * selector's target). Returns null when the value is not yet an
   * evaluated constructor.
   */
  static Con unwrapWhnfCon(Object o) {
    Object v = unwrapSettled(o);
    return (v instanceof Con c) ? c : null;
  }

  /**
   * RTS selector thunk: {@code Selector(info, target, fieldIndex)}
   * projects one lifted reference field out of an evaluated constructor,
   * e.g. {@code fst}, {@code snd}, dictionary-method and record-field
   * selectors.
   *
   * <p>The target rides thin in the inherited {@link #slot0}; the
   * projected reference-lane index rides in {@link #fieldIndex}.
   * Shortening is strictly in place (no wrapper object): when the target
   * has settled to an evaluated {@link Con} whose projected field is
   * itself already settled WHNF (a non-{@link Thunk}, unwrapping settled
   * indirections first), the constructor and {@link #tryShorten} publish
   * the field immediately and clear {@link #slot0}, so the parent
   * tuple/record is immediately unreachable and eligible for GC
   * (classic selector space leaks stay pinned otherwise). When the
   * projected field is still an unevaluated or blackholed {@link Thunk},
   * the selector keeps the parent and drives the field under a normal
   * single {@link ThunkUpdate} frame instead of publishing a raw thunk
   * (WHNF invariant). The multiplexed slot reuses the ADR 0013
   * release/acquire convergence row (L1/L6): concurrent forcers converge
   * on the same field value, last-writer-wins.
   *
   * <p>Field projection reads through {@link Con#ref(int)}, so the
   * Wave 21 cliff shapes ({@code W1R3}/{@code W1R4}/{@code W3}/{@code
   * W4} plus {@link ConN}) project exactly like the classic shapes; the
   * inline {@link Con#tag} fast path and {@link #unwrapWhnf} single
   * acquire compose with the eager peek below.
   */
  public static final class Selector extends Thunk {
    /** Projected reference-lane field index (among the constructor's refs). */
    final int fieldIndex;

    /** Direct instantiation (tests, codegen); runs the eager WHNF peek. */
    public Selector(Info info, Object target, int fieldIndex) {
      super(info, false);
      if (target == null) {
        throw new NullPointerException("selector target is null");
      }
      if (fieldIndex < 0) {
        throw negativeFieldIndex(fieldIndex);
      }
      this.fieldIndex = fieldIndex;
      this.slot0 = target;
      // Eager WHNF peek at allocation: a target that is already an
      // evaluated Con publishes its field immediately, without frames and
      // without retaining the parent.
      tryShorten();
    }

    /**
     * Cold negative-index refusal, outlined (See Note [B3 Thunk CAF
     * Cold-Format Outlining]): keeps the string assembly off the
     * allocation path. Never returns normally.
     */
    private static IllegalArgumentException negativeFieldIndex(int fieldIndex) {
      return new IllegalArgumentException("selector field index is negative: " + fieldIndex);
    }

    /** Projected reference-lane field index. */
    public int fieldIndex() {
      return fieldIndex;
    }

    /** Live target while unevaluated; null once shortened/published. */
    public Object target() {
      if (slotPlain() != UNEVAL_SENTINEL) {
        return null;
      }
      return slot0;
    }

    /**
     * Opportunistic in-place shortening: when the target is (or has since
     * become) an evaluated {@link Con} whose projected field is already
     * settled WHNF (a non-{@link Thunk}, unwrapping settled indirections
     * first), publish the selected field and clear the target slot. A
     * still-unevaluated or blackholed target, or a still-lazy projected
     * field, keeps the parent (entering then drives the field under a
     * normal {@link ThunkUpdate} frame instead of publishing a raw thunk,
     * preserving the WHNF invariant). Returns true when the selector is
     * published afterwards (already published counts). Never forces
     * evaluation; a still-unevaluated target returns false. A no-op peek
     * when shortening is killed.
     */
    public boolean tryShorten() {
      Object cur = slotAcquire();
      if (cur != UNEVAL_SENTINEL) {
        return decodeState(cur) == INDIRECTION;
      }
      return tryShortenKnownUnevaluated();
    }

    /*
     * Note [W43 Selector Known-Unevaluated Shorten]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * Three hot entry sites (`Selector.enter`, `forceDirect`, and
     * `enterForCaseReturnSlow`) read the selector slot immediately before
     * shortening and observe `UNEVAL_SENTINEL`. Re-acquiring the same slot
     * inside `tryShorten` costs a second `isSingleCarrierFast` poll
     * (`Thread.currentThread` plus two speculation invokers) and a second
     * slot load on every selector entry along lazy recursive structures.
     * `tryShortenKnownUnevaluated` skips that re-read: the caller lends its
     * fresh `UNEVAL_SENTINEL` observation, so the hit path (target settled,
     * field settled) publishes with one poll total.
     *
     * The miss path re-reads the slot once and reports the settled state
     * exactly like `tryShorten`, so every interleaving matches: a concurrent
     * publish between the caller's read and the peek clears `slot0`
     * (every publish path ends in `clearEnv`), making the peek miss, and
     * the re-read then observes the `INDIRECTION` and reports settled
     * instead of faulting on the cleared target. A concurrent claim reads
     * back as not-settled and the caller drives the target normally.
     * See Note [Stingy Selector Peek Outline] for the allocation-site twin.
     */

    /**
     * Shorten under a caller-lent unevaluated observation (See Note [W43
     * Selector Known-Unevaluated Shorten]). The caller must have read this
     * selector's slot (via {@link #slotAcquire} or {@link #slotAcquireOf})
     * and observed {@link #UNEVAL_SENTINEL} with no safepoint, lock, or
     * blocking call in between. Returns true when the selector is published
     * afterwards (a concurrent publish that lands before the miss-path
     * re-read counts, exactly like {@link #tryShorten}).
     */
    public boolean tryShortenKnownUnevaluated() {
      if (!isSelectorShorteningEnabled()) {
        return false;
      }
      Con con = unwrapWhnfCon(slot0);
      if (con != null && fieldIndex < con.refCount()) {
        Object field = unwrapSettled(con.ref(fieldIndex));
        if (field != null && !(field instanceof Thunk)) {
          publish(field);
          return true;
        }
      }
      // Peek missed: re-read once so a concurrent publish that cleared the
      // target reports settled exactly like tryShorten (see the Note).
      Object cur = slotAcquire();
      return cur != UNEVAL_SENTINEL && decodeState(cur) == INDIRECTION;
    }

    /**
     * Peek the selected field without forcing or mutating: the field when
     * the target is already an evaluated {@link Con} (or settled to a
     * non-thunk value), else null.
     */
    public Object peekField() {
      // See Note [Fused Indirection Peek]: the fresh slot read decodes
      // inline, skipping the second poll and read the old payload call paid.
      Object cur = slotAcquire();
      if (cur != UNEVAL_SENTINEL) {
        return unboxIfIndirect(cur);
      }
      Con con = unwrapWhnfCon(slot0);
      if (con == null || fieldIndex >= con.refCount()) {
        return null;
      }
      Object v = unwrapSettled(con.ref(fieldIndex));
      return (v instanceof Thunk) ? null : v;
    }

    @Override
    public int enter(Fiber f) {
      Object cur = slotAcquire();
      if (cur != UNEVAL_SENTINEL) {
        return super.enter(f);
      }
      // See Note [W43 Selector Known-Unevaluated Shorten]: cur above is a
      // fresh UNEVAL_SENTINEL read, so skip tryShorten's redundant re-read.
      if (tryShortenKnownUnevaluated()) {
        return super.enter(f);
      }
      Object s = slot0;
      if (s instanceof Thunk) {
        // Evaluate the target under a SelectorFrame, preserving the full
        // ADR 0013 L1-L5 machine of the target (claim, blackhole, waiter
        // park, owner-death revert). This selector itself takes no
        // blackhole: concurrent forcers each drive the shared target and
        // converge on the same field (L6 last-writer-wins on identical
        // values), so no waiter can be orphaned here.
        if (!f.reserve(0, 2)) {
          return f.reserveFailed();
        }
        f.pushR(this);
        f.pushInfo(SelectorFrame.frame());
        f.r[0] = s;
        return Abi.ENTER;
      }
      // Settled target (the allocation-time peek kept a Con whose field
      // was still lazy) whose field is still unevaluated after
      // tryShortenKnownUnevaluated() above: drive the lazy field under the
      // normal update frame (single
      // frame, never a raw thunk payload).
      Con con = unwrapWhnfCon(s);
      if (con == null) {
        return f.fault("selector target is neither a thunk nor an evaluated constructor");
      }
      if (fieldIndex >= con.refCount()) {
        return f.fault("selector field index out of range");
      }
      Object ft = unwrapSettled(con.ref(fieldIndex));
      if (ft == null) {
        return f.fault("selector projected a null field");
      }
      if (ft instanceof Thunk thunk) {
        if (!f.reserve(0, 2)) {
          return f.reserveFailed();
        }
        f.pushR(this);
        f.pushInfo(ThunkUpdate.frame());
        CausalJfrTelemetry.onManualUpdatePush(f, this);
        f.r[0] = thunk;
        return Abi.ENTER;
      }
      // Raced to settled between the peek and now: publish and enter.
      publish(ft);
      return super.enter(f);
    }

    @Override
    public void setEnvWord2(long w0, long w1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed Selector thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef3(Object r0, Object r1, Object r2) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed Selector thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref2(long w0, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed Selector thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref1(long w0, long w1, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed Selector thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref2(long w0, long w1, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed Selector thunk cannot change shape; allocate via new Thunk");
    }
  }

  /**
   * Selector continuation frame: one reference slot holding the {@link
   * Selector} under the Info. On return from the evaluated target ({@code
   * r[0]} is the target's WHNF), publish the projected field (clearing
   * the parent) and return it; a projected field that is itself
   * unevaluated is driven under the normal {@link ThunkUpdate} frame
   * instead of publishing a raw thunk. On synchronous failure, raise
   * through like {@link ThunkUpdate} so the projection never re-runs
   * stale state.
   */
  public static final class SelectorFrame extends Code {
    private SelectorFrame() {}

    private static final SelectorFrame CODE = new SelectorFrame();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "<selector>", 0, 1, 0, 1);

    public static Info frame() {
      return FRAME;
    }

    @Override
    public int run(int label, Fiber f) {
      Object result = unwrapSettled(f.r[0]);
      Object top = f.popR();
      Object raw = f.popR();
      if (!(top instanceof Info)) {
        return f.fault("SELECTOR frame without an Info");
      }
      if (!(raw instanceof Selector sel)) {
        return f.fault("SELECTOR frame without a Selector");
      }
      Con con = unwrapWhnfCon(result);
      if (con == null) {
        return f.fault("selector target did not evaluate to a constructor");
      }
      if (sel.fieldIndex >= con.refCount()) {
        return f.fault("selector field index out of range");
      }
      Object field = unwrapSettled(con.ref(sel.fieldIndex));
      if (field == null) {
        return f.fault("selector projected a null field");
      }
      if (field instanceof Thunk ft) {
        // The projected field is itself lazy: drive it under the normal
        // update frame (WHNF invariant: never publish the raw thunk as
        // this selector's indirection payload). The parent stays in the
        // slot until publish, so tracing stays conservative.
        if (!f.reserve(0, 2)) {
          return f.reserveFailed();
        }
        f.pushR(sel);
        f.pushInfo(ThunkUpdate.frame());
        CausalJfrTelemetry.onManualUpdatePush(f, sel);
        f.r[0] = ft;
        return Abi.ENTER;
      }
      sel.publish(field);
      f.r[0] = field;
      return Abi.RETURN;
    }

    @Override
    public int unwind(Fiber f) {
      if (f.deliveringAsync) {
        return f.fault("SELECTOR sync unwind entered during async delivery");
      }
      Object top = f.popR();
      Object raw = f.popR();
      if (!(top instanceof Info)) {
        return f.fault("SELECTOR unwind without an Info");
      }
      if (raw instanceof Selector sel) {
        if (f.raised != null && !HsException.STACK_OVERFLOW.equals(f.raised.tag())) {
          sel.publishRaise(f.raised);
        }
      }
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /**
   * Non-updating single-entry thunk. Entering a {@code SingleEntry} does
   * NOT push an update frame, does NOT execute the claim CAS ({@code
   * BLACKHOLE}), and does NOT {@link #publish} an indirection on
   * completion: it loads its captured environment and jumps straight to
   * {@code code.run}, just like a 0-arity function call (INV-STACK-002,
   * composes with Wave 20's single-carrier {@link #publish} release and
   * OptimisticEval: eager bindings never allocate this shape at all).
   *
   * <p>Because it never transitions to {@code BLACKHOLE}, an async {@code
   * throwTo} unwinding mid-evaluation leaves no blackhole that could get
   * permanently stuck (L4 vacuous). Skipping memoization never duplicates
   * observable work because the compiler lowering restricts this shape to
   * locally proven non-escaping single-use bindings (at most once along
   * any control-flow path, never captured into heap {@code Con}s or
   * multi-shot continuations).
   *
   * <p>Entering drops the captured environment immediately after loading
   * it into the registers (INV-HEAP-002): the body runs with its free
   * variables in {@code f.w}/{@code f.r}, so the cell retains nothing.
   */
  public static sealed class SingleEntry extends Thunk
      permits SingleEntry.R2, SingleEntry.R3, SingleEntry.W1, SingleEntry.W2,
          SingleEntry.W1R1, SingleEntry.W1R2, SingleEntry.W2R1, SingleEntry.W2R2 {
    /** Dynamic single-entry thunk for direct instantiation or factories. */
    public SingleEntry(Info info) {
      super(info, false);
    }

    /** Dynamic general-environment single-entry thunk. */
    public SingleEntry(Info info, long[] words, Object[] refs) {
      super(info, words, refs);
    }

    @Override
    public int enter(Fiber f) {
      loadEnv(f);
      clearEnv();
      f.next = info;
      return Abi.CONTINUE;
    }

    @Override
    public void publish(Object value) {
      // No memoization by construction: release the captured environment
      // for GC but store no indirection, wake no waiters (none can exist:
      // enter never parks). Stays UNEVALUATED so WeakTrace keeps tracing
      // semantics simple; the cell itself is single-use garbage afterwards.
      clearEnv();
    }

    @Override
    public void publishRaise(HsException ex) {
      clearEnv();
    }

    @Override
    public void publishApStack(ApStack ap) {
      clearEnv();
    }

    @Override
    public void revertBlackhole() {
      // No blackhole ever exists; nothing to revert.
    }

    @Override
    public void setEnvWord2(long w0, long w1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed SingleEntry thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvRef3(Object r0, Object r1, Object r2) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed SingleEntry thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord1Ref2(long w0, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed SingleEntry thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref1(long w0, long w1, Object r0) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed SingleEntry thunk cannot change shape; allocate via new Thunk");
    }

    @Override
    public void setEnvWord2Ref2(long w0, long w1, Object r0, Object r1) {
      requireUnclaimed();
      throw new IllegalStateException(
          "factory-sealed SingleEntry thunk cannot change shape; allocate via new Thunk");
    }

    // ------------------------------------------------------------------
    // Wave 30E flat shapes: zero array/Env allocation. The first reference
    // reuses the inherited slot0 (like Thunk.R2/W1R1); every other lane is
    // a scalar field (never an array). Single-entry cells never publish,
    // so liveness cannot be read off the multiplexed slot (it stays
    // UNEVALUATED for life): each shape carries an explicit live bit,
    // cleared by clearEnv, gating every lane accessor (a captured r0 in
    // slot0 could legitimately be null in synthetic unit tests).
    // ------------------------------------------------------------------

    /** Two-reference non-updating single-entry thunk. */
    public static final class R2 extends SingleEntry {
      Object r1;
      private boolean live = true;

      /** Dynamic two-reference single-entry thunk. */
      public R2(Info info, Object r0, Object r1) {
        super(info);
        this.slot0 = r0;
        this.r1 = r1;
      }

      @Override
      public int refCount() {
        return live ? 2 : 0;
      }

      @Override
      public int wordCount() {
        return 0;
      }

      @Override
      public Object refAt(int i) {
        if (live) {
          if (i == 0) {
            return slot0;
          }
          if (i == 1) {
            return r1;
          }
        }
        throw noRefField(i);
      }

      @Override
      public long wordAt(int i) {
        throw noWordField(i);
      }

      @Override
      public Object[] refs() {
        return live ? new Object[] {slot0, r1} : EMPTY_REFS;
      }

      @Override
      public long[] words() {
        return EMPTY_WORDS;
      }

      @Override
      void loadEnv(Fiber f) {
        f.r[0] = slot0;
        f.r[1] = r1;
      }

      @Override
      void clearEnv() {
        slot0 = null;
        r1 = null;
        live = false;
      }

      @Override
      public void setEnvRef2(Object r0, Object r1) {
        requireUnclaimed();
        this.slot0 = r0;
        this.r1 = r1;
        this.live = true;
      }

      @Override
      public void setEnv(long[] words, Object[] refs) {
        requireUnclaimed();
        int nw = words == null ? 0 : words.length;
        int nr = refs == null ? 0 : refs.length;
        if (nw == 0 && nr == 2) {
          this.slot0 = refs[0];
          this.r1 = refs[1];
          this.live = true;
          return;
        }
        throw new IllegalStateException(
            "factory-sealed SingleEntry.R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef1(Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1(long w0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1Ref1(long w0, Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.R2 thunk cannot change shape; allocate via new Thunk");
      }
    }

    /** Three-reference non-updating single-entry thunk. */
    public static final class R3 extends SingleEntry {
      Object r1;
      Object r2;
      private boolean live = true;

      /** Dynamic three-reference single-entry thunk. */
      public R3(Info info, Object r0, Object r1, Object r2) {
        super(info);
        this.slot0 = r0;
        this.r1 = r1;
        this.r2 = r2;
      }

      @Override
      public int refCount() {
        return live ? 3 : 0;
      }

      @Override
      public int wordCount() {
        return 0;
      }

      @Override
      public Object refAt(int i) {
        if (live) {
          if (i == 0) {
            return slot0;
          }
          if (i == 1) {
            return r1;
          }
          if (i == 2) {
            return r2;
          }
        }
        throw noRefField(i);
      }

      @Override
      public long wordAt(int i) {
        throw noWordField(i);
      }

      @Override
      public Object[] refs() {
        return live ? new Object[] {slot0, r1, r2} : EMPTY_REFS;
      }

      @Override
      public long[] words() {
        return EMPTY_WORDS;
      }

      @Override
      void loadEnv(Fiber f) {
        f.r[0] = slot0;
        f.r[1] = r1;
        f.r[2] = r2;
      }

      @Override
      void clearEnv() {
        slot0 = null;
        r1 = null;
        r2 = null;
        live = false;
      }

      @Override
      public void setEnv(long[] words, Object[] refs) {
        requireUnclaimed();
        int nw = words == null ? 0 : words.length;
        int nr = refs == null ? 0 : refs.length;
        if (nw == 0 && nr == 3) {
          this.slot0 = refs[0];
          this.r1 = refs[1];
          this.r2 = refs[2];
          this.live = true;
          return;
        }
        throw new IllegalStateException(
            "factory-sealed SingleEntry.R3 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef1(Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.R3 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef2(Object r0, Object r1) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.R3 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1(long w0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.R3 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1Ref1(long w0, Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.R3 thunk cannot change shape; allocate via new Thunk");
      }
    }

    /** Single-word non-updating single-entry thunk. */
    public static final class W1 extends SingleEntry {
      long w0;
      private boolean live = true;

      /** Dynamic single-word single-entry thunk. */
      public W1(Info info, long w0) {
        super(info);
        this.w0 = w0;
      }

      @Override
      public int refCount() {
        return 0;
      }

      @Override
      public int wordCount() {
        return live ? 1 : 0;
      }

      @Override
      public Object refAt(int i) {
        throw noRefField(i);
      }

      @Override
      public long wordAt(int i) {
        if (live && i == 0) {
          return w0;
        }
        throw noWordField(i);
      }

      @Override
      public Object[] refs() {
        return EMPTY_REFS;
      }

      @Override
      public long[] words() {
        return live ? new long[] {w0} : EMPTY_WORDS;
      }

      @Override
      void loadEnv(Fiber f) {
        f.w[0] = w0;
        f.r[0] = null;
      }

      @Override
      void clearEnv() {
        w0 = 0L;
        live = false;
      }

      @Override
      public void setEnvWord1(long w0) {
        requireUnclaimed();
        this.w0 = w0;
        this.live = true;
      }

      @Override
      public void setEnv(long[] words, Object[] refs) {
        requireUnclaimed();
        int nw = words == null ? 0 : words.length;
        int nr = refs == null ? 0 : refs.length;
        if (nw == 1 && nr == 0) {
          this.w0 = words[0];
          this.live = true;
          return;
        }
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef1(Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef2(Object r0, Object r1) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1Ref1(long w0, Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1 thunk cannot change shape; allocate via new Thunk");
      }
    }

    /** Two-word non-updating single-entry thunk. */
    public static final class W2 extends SingleEntry {
      long w0;
      long w1;
      private boolean live = true;

      /** Dynamic two-word single-entry thunk. */
      public W2(Info info, long w0, long w1) {
        super(info);
        this.w0 = w0;
        this.w1 = w1;
      }

      @Override
      public int refCount() {
        return 0;
      }

      @Override
      public int wordCount() {
        return live ? 2 : 0;
      }

      @Override
      public Object refAt(int i) {
        throw noRefField(i);
      }

      @Override
      public long wordAt(int i) {
        if (live) {
          if (i == 0) {
            return w0;
          }
          if (i == 1) {
            return w1;
          }
        }
        throw noWordField(i);
      }

      @Override
      public Object[] refs() {
        return EMPTY_REFS;
      }

      @Override
      public long[] words() {
        return live ? new long[] {w0, w1} : EMPTY_WORDS;
      }

      @Override
      void loadEnv(Fiber f) {
        f.w[0] = w0;
        f.w[1] = w1;
        f.r[0] = null;
      }

      @Override
      void clearEnv() {
        w0 = 0L;
        w1 = 0L;
        live = false;
      }

      @Override
      public void setEnv(long[] words, Object[] refs) {
        requireUnclaimed();
        int nw = words == null ? 0 : words.length;
        int nr = refs == null ? 0 : refs.length;
        if (nw == 2 && nr == 0) {
          this.w0 = words[0];
          this.w1 = words[1];
          this.live = true;
          return;
        }
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef1(Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef2(Object r0, Object r1) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1(long w0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1Ref1(long w0, Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2 thunk cannot change shape; allocate via new Thunk");
      }
    }

    /** One-word plus one-reference non-updating single-entry thunk. */
    public static final class W1R1 extends SingleEntry {
      long w0;
      private boolean live = true;

      /** Dynamic one-word one-reference single-entry thunk. */
      public W1R1(Info info, long w0, Object r0) {
        super(info);
        this.w0 = w0;
        this.slot0 = r0;
      }

      @Override
      public int refCount() {
        return live ? 1 : 0;
      }

      @Override
      public int wordCount() {
        return live ? 1 : 0;
      }

      @Override
      public Object refAt(int i) {
        if (live && i == 0) {
          return slot0;
        }
        throw noRefField(i);
      }

      @Override
      public long wordAt(int i) {
        if (live && i == 0) {
          return w0;
        }
        throw noWordField(i);
      }

      @Override
      public Object[] refs() {
        return live ? new Object[] {slot0} : EMPTY_REFS;
      }

      @Override
      public long[] words() {
        return live ? new long[] {w0} : EMPTY_WORDS;
      }

      @Override
      void loadEnv(Fiber f) {
        f.w[0] = w0;
        f.r[0] = slot0;
      }

      @Override
      void clearEnv() {
        w0 = 0L;
        slot0 = null;
        live = false;
      }

      @Override
      public void setEnvWord1Ref1(long w0, Object r0) {
        requireUnclaimed();
        this.w0 = w0;
        this.slot0 = r0;
        this.live = true;
      }

      @Override
      public void setEnv(long[] words, Object[] refs) {
        requireUnclaimed();
        int nw = words == null ? 0 : words.length;
        int nr = refs == null ? 0 : refs.length;
        if (nw == 1 && nr == 1) {
          this.w0 = words[0];
          this.slot0 = refs[0];
          this.live = true;
          return;
        }
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1R1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef1(Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1R1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef2(Object r0, Object r1) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1R1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1(long w0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1R1 thunk cannot change shape; allocate via new Thunk");
      }
    }

    /** One-word plus two-reference non-updating single-entry thunk. */
    public static final class W1R2 extends SingleEntry {
      long w0;
      Object r1;
      private boolean live = true;

      /** Dynamic one-word two-reference single-entry thunk. */
      public W1R2(Info info, long w0, Object r0, Object r1) {
        super(info);
        this.w0 = w0;
        this.slot0 = r0;
        this.r1 = r1;
      }

      @Override
      public int refCount() {
        return live ? 2 : 0;
      }

      @Override
      public int wordCount() {
        return live ? 1 : 0;
      }

      @Override
      public Object refAt(int i) {
        if (live) {
          if (i == 0) {
            return slot0;
          }
          if (i == 1) {
            return r1;
          }
        }
        throw noRefField(i);
      }

      @Override
      public long wordAt(int i) {
        if (live && i == 0) {
          return w0;
        }
        throw noWordField(i);
      }

      @Override
      public Object[] refs() {
        return live ? new Object[] {slot0, r1} : EMPTY_REFS;
      }

      @Override
      public long[] words() {
        return live ? new long[] {w0} : EMPTY_WORDS;
      }

      @Override
      void loadEnv(Fiber f) {
        f.w[0] = w0;
        f.r[0] = slot0;
        f.r[1] = r1;
      }

      @Override
      void clearEnv() {
        w0 = 0L;
        slot0 = null;
        r1 = null;
        live = false;
      }

      @Override
      public void setEnv(long[] words, Object[] refs) {
        requireUnclaimed();
        int nw = words == null ? 0 : words.length;
        int nr = refs == null ? 0 : refs.length;
        if (nw == 1 && nr == 2) {
          this.w0 = words[0];
          this.slot0 = refs[0];
          this.r1 = refs[1];
          this.live = true;
          return;
        }
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef1(Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef2(Object r0, Object r1) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1(long w0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1Ref1(long w0, Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W1R2 thunk cannot change shape; allocate via new Thunk");
      }
    }

    /** Two-word plus one-reference non-updating single-entry thunk. */
    public static final class W2R1 extends SingleEntry {
      long w0;
      long w1;
      private boolean live = true;

      /** Dynamic two-word one-reference single-entry thunk. */
      public W2R1(Info info, long w0, long w1, Object r0) {
        super(info);
        this.w0 = w0;
        this.w1 = w1;
        this.slot0 = r0;
      }

      @Override
      public int refCount() {
        return live ? 1 : 0;
      }

      @Override
      public int wordCount() {
        return live ? 2 : 0;
      }

      @Override
      public Object refAt(int i) {
        if (live && i == 0) {
          return slot0;
        }
        throw noRefField(i);
      }

      @Override
      public long wordAt(int i) {
        if (live) {
          if (i == 0) {
            return w0;
          }
          if (i == 1) {
            return w1;
          }
        }
        throw noWordField(i);
      }

      @Override
      public Object[] refs() {
        return live ? new Object[] {slot0} : EMPTY_REFS;
      }

      @Override
      public long[] words() {
        return live ? new long[] {w0, w1} : EMPTY_WORDS;
      }

      @Override
      void loadEnv(Fiber f) {
        f.w[0] = w0;
        f.w[1] = w1;
        f.r[0] = slot0;
      }

      @Override
      void clearEnv() {
        w0 = 0L;
        w1 = 0L;
        slot0 = null;
        live = false;
      }

      @Override
      public void setEnv(long[] words, Object[] refs) {
        requireUnclaimed();
        int nw = words == null ? 0 : words.length;
        int nr = refs == null ? 0 : refs.length;
        if (nw == 2 && nr == 1) {
          this.w0 = words[0];
          this.w1 = words[1];
          this.slot0 = refs[0];
          this.live = true;
          return;
        }
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef1(Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef2(Object r0, Object r1) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1(long w0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R1 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1Ref1(long w0, Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R1 thunk cannot change shape; allocate via new Thunk");
      }
    }

    /** Two-word plus two-reference non-updating single-entry thunk. */
    public static final class W2R2 extends SingleEntry {
      long w0;
      long w1;
      Object r1;
      private boolean live = true;

      /** Dynamic two-word two-reference single-entry thunk. */
      public W2R2(Info info, long w0, long w1, Object r0, Object r1) {
        super(info);
        this.w0 = w0;
        this.w1 = w1;
        this.slot0 = r0;
        this.r1 = r1;
      }

      @Override
      public int refCount() {
        return live ? 2 : 0;
      }

      @Override
      public int wordCount() {
        return live ? 2 : 0;
      }

      @Override
      public Object refAt(int i) {
        if (live) {
          if (i == 0) {
            return slot0;
          }
          if (i == 1) {
            return r1;
          }
        }
        throw noRefField(i);
      }

      @Override
      public long wordAt(int i) {
        if (live) {
          if (i == 0) {
            return w0;
          }
          if (i == 1) {
            return w1;
          }
        }
        throw noWordField(i);
      }

      @Override
      public Object[] refs() {
        return live ? new Object[] {slot0, r1} : EMPTY_REFS;
      }

      @Override
      public long[] words() {
        return live ? new long[] {w0, w1} : EMPTY_WORDS;
      }

      @Override
      void loadEnv(Fiber f) {
        f.w[0] = w0;
        f.w[1] = w1;
        f.r[0] = slot0;
        f.r[1] = r1;
      }

      @Override
      void clearEnv() {
        w0 = 0L;
        w1 = 0L;
        slot0 = null;
        r1 = null;
        live = false;
      }

      @Override
      public void setEnv(long[] words, Object[] refs) {
        requireUnclaimed();
        int nw = words == null ? 0 : words.length;
        int nr = refs == null ? 0 : refs.length;
        if (nw == 2 && nr == 2) {
          this.w0 = words[0];
          this.w1 = words[1];
          this.slot0 = refs[0];
          this.r1 = refs[1];
          this.live = true;
          return;
        }
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef1(Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvRef2(Object r0, Object r1) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1(long w0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R2 thunk cannot change shape; allocate via new Thunk");
      }

      @Override
      public void setEnvWord1Ref1(long w0, Object r0) {
        requireUnclaimed();
        throw new IllegalStateException(
            "factory-sealed SingleEntry.W2R2 thunk cannot change shape; allocate via new Thunk");
      }
    }
  }

  // ------------------------------------------------------------------
  // Captured environment (base array lanes + virtuals).
  // ------------------------------------------------------------------

  void requireUnclaimed() {
    if (stateOrPayload != UNEVAL_SENTINEL) {
      throw new IllegalStateException("thunk environment set after entry");
    }
  }

  /** Plain read of the multiplexed slot (safe-point, test, and accessor paths). */
  Object slotPlain() {
    return stateOrPayload;
  }

  /**
   * Install free variables after construction (recursive let groups allocate
   * thunks first, then fill environments that name siblings). The payload
   * canonicalizes exactly like the constructors: empty to {@code null}, a
   * lone reference thin, anything wider to an {@link Env} (cloned unless
   * the fast runtime aliases).
   */
  public void setEnv(long[] words, Object[] refs) {
    requireUnclaimed();
    this.slot0 = canonicalEnv(words, refs);
  }

  /**
   * Install a single-reference environment after construction. Pre-publication
   * only: refuses once the thunk has been entered. The ref sits thin in
   * {@link #slot0}: no array allocation.
   */
  public void setEnvRef1(Object r0) {
    requireUnclaimed();
    this.slot0 = r0;
  }

  /**
   * Install a two-reference environment after construction. Pre-publication
   * only: refuses once the thunk has been entered.
   */
  public void setEnvRef2(Object r0, Object r1) {
    requireUnclaimed();
    this.slot0 = new Env(EMPTY_WORDS, new Object[] {r0, r1});
  }

  /**
   * Install a single-word environment after construction. Pre-publication
   * only: refuses once the thunk has been entered.
   */
  public void setEnvWord1(long w0) {
    requireUnclaimed();
    this.slot0 = new Env(new long[] {w0}, EMPTY_REFS);
  }

  /**
   * Install a one-word plus one-reference environment after construction.
   * Pre-publication only: refuses once the thunk has been entered.
   */
  public void setEnvWord1Ref1(long w0, Object r0) {
    requireUnclaimed();
    this.slot0 = new Env(new long[] {w0}, new Object[] {r0});
  }

  /**
   * Wave 33C: install a two-word environment after construction
   * (recursive-let knot-tying). Array-free. Pre-publication only: refuses
   * once the thunk has been entered.
   */
  public void setEnvWord2(long w0, long w1) {
    requireUnclaimed();
    this.slot0 = new EnvW2(w0, w1);
  }

  /**
   * Wave 33C: install a three-reference environment after construction.
   * Array-free. Pre-publication only: refuses once the thunk has been
   * entered.
   */
  public void setEnvRef3(Object r0, Object r1, Object r2) {
    requireUnclaimed();
    this.slot0 = new EnvR3(r0, r1, r2);
  }

  /**
   * Wave 33C: install a one-word plus two-reference environment after
   * construction. Array-free. Pre-publication only: refuses once the thunk
   * has been entered.
   */
  public void setEnvWord1Ref2(long w0, Object r0, Object r1) {
    requireUnclaimed();
    this.slot0 = new EnvW1R2(w0, r0, r1);
  }

  /**
   * Wave 33C: install a two-word plus one-reference environment after
   * construction. Array-free. Pre-publication only: refuses once the thunk
   * has been entered.
   */
  public void setEnvWord2Ref1(long w0, long w1, Object r0) {
    requireUnclaimed();
    this.slot0 = new EnvW2R1(w0, w1, r0);
  }

  /**
   * Wave 33C: install a two-word plus two-reference environment after
   * construction. Array-free. Pre-publication only: refuses once the thunk
   * has been entered.
   */
  public void setEnvWord2Ref2(long w0, long w1, Object r0, Object r1) {
    requireUnclaimed();
    this.slot0 = new EnvW2R2(w0, w1, r0, r1);
  }

  /**
   * Lock-free slot read: a plain field load on the registered
   * single-capability carrier (no concurrent writer can exist there — see
   * the class javadoc), otherwise the single {@code getAcquire} (R3F-4: pairs
   * with the publisher's release store; state and payload stay atomically one
   * reference). Locked sections keep their explicit acquire reads.
   * See Note [Thunk Single-Word Claim-Publish-Revert].
   */
  Object slotAcquire() {
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      return stateOrPayload;
    }
    return STATE_OR_PAYLOAD.getAcquire(this);
  }

  /** Static form of {@link #slotAcquire()} for peer-thunk walks. */
  static Object slotAcquireOf(Thunk t) {
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      return t.stateOrPayload;
    }
    return STATE_OR_PAYLOAD.getAcquire(t);
  }

  /** Acquire-read the state, decoded from the multiplexed slot. */
  public int stateAcquire() {
    return decodeState(slotAcquire());
  }

  /**
   * The indirectee after a successful publish; null otherwise. Acquire-read
   * (R3F-4): pairs with the publisher's {@code STATE_OR_PAYLOAD.setRelease}.
   * Collision carriers are unwrapped so synthetic unit-test values
   * round-trip; the torn-plant null slot reads back as null.
   */
  public Object payload() {
    return unboxIfIndirect(slotAcquire());
  }

  /**
   * Note [W278 Single-Read Indirection Hop]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * One {@link #slotAcquireOf} read decoded through {@link #unboxIfIndirect}:
   * the payload when the slot holds {@link #INDIRECTION}, else null (a torn
   * {@code null} indirection and a boxed-{@code null} payload also answer
   * null, exactly the verdict the old {@code stateAcquire} + {@code payload}
   * pair produced at every chase site: non-indirection refused, null
   * payload refused downstream, Pap/Thunk payloads passed through). Halves
   * the speculation polls and acquire fences per hop on the WHNF chase
   * (INV-RTS-004: the single acquire still pairs with the publisher's
   * release store over the one multiplexed word, state and payload can
   * never tear). The chase between decode and use holds no safepoint,
   * lock, or blocking call, so the single-carrier widening discipline and
   * INV-STACK-001..005 are unchanged.
   */
  static Object indirectPayloadOf(Thunk t) {
    return unboxIfIndirect(slotAcquireOf(t));
  }

  /*
   * Note [W281 Poll-Hoisted Pap Chase]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The Apply indirection chases (resolveIndirectionPap, which debits
   * one fuel unit per hop, and peekIndirectionPap, which never debits)
   * used to loop indirectPayloadOf: one isSingleCarrierFast poll plus
   * one slot read per hop, then the sentinel/Fiber/ContendedBlackhole
   * decode in unboxIfIndirect, then the caller's Pap/Thunk tests. The
   * fused chase below polls once per chase (plain reads on the fast
   * lane, one STATE_OR_PAYLOAD.getAcquire per hop otherwise; same
   * widening discipline as Note [W44 Settled-Chase Single-Read Hoist]:
   * no safepoint, lock, or blocking call sits between the poll and the
   * last hop, and the single acquire still pairs with the publisher's
   * release store over the one multiplexed word, INV-RTS-004 intact).
   * The verdict per hop is identical: a raw Pap/Thunk slot value is
   * disjoint from the sentinel, Fiber, ContendedBlackhole, and
   * BoxedPayload carriers (boxIfNeeded never wraps a Pap/Thunk), so the
   * monomorphic first test returns it exactly as unboxIfIndirect did,
   * and every other shape rides the unchanged decode. Fuel debits
   * (i + 1) only on a Pap hit when debitFuel holds, exactly as the
   * resolve site did; peek passes false and never debits. No explicit
   * stack traffic, safe point, or Java-frame state is introduced
   * (INV-STACK-001/002/003 unchanged). 100% general-purpose: the chase
   * fires on closure shape only, never on a benchmark or symbol
   * (INV-QUAL-006).
   */
  static Pap chasePapPayload(Thunk thunk, Fiber f, boolean debitFuel, int hops) {
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      return chasePapPlain(thunk, f, debitFuel, hops);
    }
    return chasePapAcquire(thunk, f, debitFuel, hops);
  }

  /** Fast-lane Pap chase: plain reads under the chase's single poll. */
  private static Pap chasePapPlain(Thunk thunk, Fiber f, boolean debitFuel, int hops) {
    Thunk cur = thunk;
    for (int i = 0; i < hops; i++) {
      Object raw = cur.stateOrPayload;
      Object p = raw instanceof Pap || raw instanceof Thunk ? raw : unboxIfIndirect(raw);
      if (p instanceof Pap pap) {
        if (debitFuel) {
          f.fuel -= (i + 1);
        }
        return pap;
      }
      if (p instanceof Thunk next) {
        cur = next;
        continue;
      }
      return null;
    }
    return null;
  }

  /** Acquire-lane twin of {@link #chasePapPlain} (verdicts identical). */
  private static Pap chasePapAcquire(Thunk thunk, Fiber f, boolean debitFuel, int hops) {
    Thunk cur = thunk;
    for (int i = 0; i < hops; i++) {
      Object raw = STATE_OR_PAYLOAD.getAcquire(cur);
      Object p = raw instanceof Pap || raw instanceof Thunk ? raw : unboxIfIndirect(raw);
      if (p instanceof Pap pap) {
        if (debitFuel) {
          f.fuel -= (i + 1);
        }
        return pap;
      }
      if (p instanceof Thunk next) {
        cur = next;
        continue;
      }
      return null;
    }
    return null;
  }

  /*
   * Note [Fused Indirection Peek]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The old indirection-peek shape paired {@code stateAcquire} (one
   * {@code isSingleCarrierFast} poll plus one slot read) with {@code
   * payload} (a second poll plus a second read) on every hop:
   * {@code StableTable.mkName} paid two polls and two {@code VarHandle}
   * fences per {@code makeStableName#} chase step, and {@code
   * Selector.peekField} paid the same pair on every peek. The second
   * fence is redundant beyond INV-RTS-004: a single acquire already
   * pairs with the publisher's release store and carries the same
   * state-plus-payload atom (ADR 0013 single-word slot, R3F-4), so the
   * fused shape below reads the slot once and decodes from that one
   * snapshot. Verdicts match the old pair exactly: non-indirection
   * slots (unevaluated, black-holed, torn-plant null) answer null, and
   * an indirection answers the unboxed payload, collision carriers
   * unwrapped exactly like {@link #payload}. Observing the first
   * published snapshot instead of a possibly-newer second read is the
   * same linearizability class as Note [W44 Settled-Chase Single-Read
   * Hoist] (ADR 0013 L6 last-writer-wins: any published value is a
   * valid share). 100% general-purpose: no benchmark, symbol, or
   * posture special-casing (INV-QUAL-006); the chase between the lane
   * poll and the last decode holds no safepoint, lock, or blocking
   * call, so the single-carrier widening discipline carries over
   * unchanged. See Note [W44 Settled-Chase Single-Read Hoist].
   */

  /**
   * Single-acquire indirection peek (See Note [Fused Indirection Peek]):
   * one {@link #slotAcquire} read; the unboxed payload when the slot
   * holds {@link #INDIRECTION}, otherwise null. Fuses the old {@code
   * stateAcquire} + {@code payload} pair (two polls plus two fences)
   * with identical verdicts.
   */
  public final Object payloadIfIndirect() {
    return unboxIfIndirect(slotAcquire());
  }

  /**
   * Decode an already-read slot snapshot as an indirection peek: null
   * unless the snapshot holds {@link #INDIRECTION}, else the unboxed
   * payload. See Note [Fused Indirection Peek]. Lets a caller that
   * already holds a fresh slot read skip the second poll and read.
   */
  static Object unboxIfIndirect(Object cur) {
    if (cur == UNEVAL_SENTINEL || cur instanceof Fiber || cur instanceof ContendedBlackhole) {
      return null;
    }
    return unboxPayload(cur);
  }

  /**
   * Single-acquire WHNF peek (W19-3): one {@code
   * STATE_OR_PAYLOAD.getAcquire} read suffices to test whether this thunk
   * holds an evaluated value and fetch it. Returns the evaluated
   * indirectee (unboxed, exactly as {@link #payload()} reports it) when
   * the slot holds an evaluated value, otherwise null (unevaluated,
   * black-holed, or a null-payload indirection). A payload that is itself
   * an unevaluated {@link Thunk} is returned as-is (single level, exactly
   * like the {@link #stateAcquire}/{@link #payload} pair it replaces);
   * callers that require a {@link Con} gate with {@code instanceof} and
   * take the slow path otherwise, so chained indirections stay clean.
   * ADR 0013 multiplexes state and payload into this one reference, so
   * the single acquire can never observe a torn state/payload pair.
   */
  /*
   * Note [W285 Flattened WHNF Peek]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The single-thread WHNF peek sits on every force/apply hot loop, so
   * the base shape (every flat carrier plus {@code Selector}/{@code N})
   * carries only the slot decode: one {@link #slotAcquire} (plain read
   * under the single-carrier poll, else one {@code getAcquire} pairing
   * the publisher's release store over the one multiplexed word,
   * INV-RTS-004 unchanged), the sentinel/black-hole refusals, and the
   * collision-carrier unwrap. That straight line is under HotSpot's
   * 35-byte {@code MaxInlineSize}, so C2 inlines it unconditionally at
   * monomorphic sites. The two scalar marker shapes ({@link ThunkW1},
   * {@link PrimResult}) override this method with the identical decode
   * plus their marker arm (one read, marker first): dispatch is
   * bimorphic at worst, inside C2's {@code TypeProfileWidth = 2}
   * inline budget, and verdicts are byte-identical to the old final
   * method (marker checks were already gated on the receiver's class).
   * No safepoint, lock, or blocking call sits between poll and decode;
   * no explicit-stack state is touched (INV-STACK-001..005).
   */
  public Object unwrapWhnfOrNull() {
    Object cur = slotAcquire();
    if (cur == UNEVAL_SENTINEL || cur instanceof Fiber || cur instanceof ContendedBlackhole) {
      return null;
    }
    return unboxPayload(cur);
  }

  /**
   * Static single-acquire WHNF peek over any value (W19-3): a {@link Thunk}
   * resolves through {@link #unwrapWhnfOrNull()}, every other value rides
   * through unchanged (mirrors the W3-1 fast-path normalization in
   * generated code, which replaces an evaluated-thunk indirection with its
   * payload and leaves anything else alone).
   */
  public static Object unwrapWhnf(Object c) {
    // See Note [W287 Single-Read Evaluated Fastpath]: the static peek
    // used to dispatch virtually through the trimorphic
    // unwrapWhnfOrNull overrides. This entry stays a <=35B instanceof
    // plus direct static call (W285 inline budget) into the fused
    // single-read decode below.
    return c instanceof Thunk t ? unwrapWhnfOf(t) : c;
  }

  /**
   * Fused single-read decode behind {@link #unwrapWhnf(Object)} (See
   * Note [W287 Single-Read Evaluated Fastpath]): one {@code
   * slotAcquire} (plain on the single-carrier lane, else the single
   * {@code getAcquire} pairing with the publisher's release store,
   * INV-RTS-004) decoded locally — scalar markers box through their
   * owning receiver strictly after the acquire, unevaluated/
   * black-holed slots answer null, and every other indirection
   * unwraps collision carriers exactly like the three {@code
   * unwrapWhnfOrNull} override bodies it replaces (base, {@code
   * ThunkW1}, {@code PrimResult} verdicts identical, markers included).
   */
  private static Object unwrapWhnfOf(Thunk t) {
    Object cur = t.slotAcquire();
    if (cur == ThunkW1.W1_EVALUATED && t instanceof ThunkW1 w1) {
      return w1.boxedW1();
    }
    if (cur == PrimResult.SETTLED_PRIM && t instanceof PrimResult pr) {
      return pr.boxSettled();
    }
    if (cur == UNEVAL_SENTINEL || cur instanceof Fiber || cur instanceof ContendedBlackhole) {
      return null;
    }
    return unboxPayload(cur);
  }

  /**
   * Single-read evaluated check (See Note [W287 Single-Read Evaluated
   * Fastpath]): one {@link #slotAcquire} decoded with {@link
   * #decodeState}; true exactly when the slot holds {@link
   * #INDIRECTION} (a published payload, a scalar marker, or a collision
   * carrier wrapping one, including a boxed {@code null}). Callers that
   * need the value as well should use {@link #payloadIfIndirect}
   * instead of pairing this check with a second slot read: the old
   * {@code stateAcquire} + {@code payload} pair paid two polls and two
   * fences for one multiplexed word. The single acquire still pairs
   * with the publisher's release store (INV-RTS-004); no safepoint,
   * lock, or blocking call sits between the read and the decode.
   */
  public final boolean isEvaluatedAcquire() {
    // See Note [W290 Fused Enter Claim and Settled-Peek Chain]: decode
    // the one snapshot locally — INDIRECTION is exactly "not the
    // unevaluated sentinel and not a black hole" (decodeState's two
    // refusals; scalar markers and collision carriers fall through to
    // evaluated), so no decodeState call/int round-trip is paid. The
    // single slotAcquire still pairs with the publisher's release
    // store (INV-RTS-004); verdicts identical on every slot shape.
    Object cur = slotAcquire();
    return cur != UNEVAL_SENTINEL
        && !(cur instanceof Fiber)
        && !(cur instanceof ContendedBlackhole);
  }

  /**
   * Wave 32D: returns the {@link Con} carried by {@code x}, unwrapping at
   * most 4 evaluated-thunk indirections (an evaluated thunk may point at
   * another evaluated thunk). Never forces, never mutates, safe at any
   * point: an unevaluated, black-holed, or non-constructor value (or a
   * chain that does not settle on a {@link Con}) returns {@code x} itself.
   */
  public static Object unwrapIfCon(Object x) {
    if (x instanceof Con) {
      return x;
    }
    if (x instanceof Thunk t) {
      // See Note [W44 Settled-Chase Single-Read Hoist]: one speculation
      // poll per call, then plain reads on the fast lane (no safepoint
      // between the poll and the last hop). Verdict order is byte-identical
      // to the old per-hop `slotAcquireOf` shape on both lanes.
      if (RtsSwitchPoints.isSingleCarrierFast()) {
        return unwrapIfConPlain(x, t);
      }
      return unwrapIfConAcquire(x, t);
    }
    return x;
  }

  /**
   * Fast-lane first hop: the caller already holds a
   * fresh single-carrier observation with no safepoint since, so the slot
   * reads below are plain (see Note [W44 Settled-Chase Single-Read
   * Hoist]). Verdict order matches {@link #unwrapIfConAcquire} exactly.
   */
  private static Object unwrapIfConPlain(Object x, Thunk t) {
    // Wave 33O: direct single read; boxIfNeeded never wraps Con or
    // Thunk in BoxedPayload, so UNEVAL_SENTINEL exits with zero klass load
    // and evaluated Con resolves with one instanceof (INV-RTS-004 intact).
    Object cur = t.stateOrPayload;
    if (cur == UNEVAL_SENTINEL) {
      return x;
    }
    if (cur instanceof Con) {
      return cur;
    }
    // See Note [W287 Single-Read Evaluated Fastpath]: a settled
    // PrimResult's marker is already in hand from the single plain
    // read above, so box from that snapshot instead of re-acquiring
    // inside boxedIfSettled (which also re-polled the speculation the
    // caller hoisted). An unsettled PrimResult keeps the old verdict
    // (the original value) and never chains.
    if (cur == PrimResult.SETTLED_PRIM && t instanceof PrimResult pr) {
      return pr.boxSettled();
    }
    if (t instanceof PrimResult) {
      return x;
    }
    return cur instanceof Thunk ? unwrapIfConChainPlain(x, cur) : x;
  }

  /** Acquire-lane twin of {@link #unwrapIfConPlain} (verdicts identical). */
  private static Object unwrapIfConAcquire(Object x, Thunk t) {
    Object cur = STATE_OR_PAYLOAD.getAcquire(t);
    if (cur == UNEVAL_SENTINEL) {
      return x;
    }
    if (cur instanceof Con) {
      return cur;
    }
    // See Note [W287 Single-Read Evaluated Fastpath]: the settled
    // marker decoded from the one getAcquire above boxes from that
    // snapshot (the scalar read still follows the acquire pairing);
    // an unsettled PrimResult keeps the old original-value verdict.
    if (cur == PrimResult.SETTLED_PRIM && t instanceof PrimResult pr) {
      return pr.boxSettled();
    }
    if (t instanceof PrimResult) {
      return x;
    }
    return cur instanceof Thunk ? unwrapIfConChainAcquire(x, cur) : x;
  }

  /** Outlined multi-hop indirection chain (hops 2..4) so {@link #unwrapIfCon} stays tiny. */
  private static Object unwrapIfConChain(Object orig, Object cur) {
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      return unwrapIfConChainPlain(orig, cur);
    }
    return unwrapIfConChainAcquire(orig, cur);
  }

  /** Fast-lane chain hops: plain reads under the caller's poll (see Note [W44]). */
  private static Object unwrapIfConChainPlain(Object orig, Object cur) {
    for (int i = 1; i < 4; i++) {
      // See Note [W287 Single-Read Evaluated Fastpath]: read the hop
      // slot once (plain, under the caller's poll); a settled
      // PrimResult mid-chain boxes from that snapshot, never the
      // marker, and an unsettled one keeps the original value.
      Object p = ((Thunk) cur).stateOrPayload;
      if (cur instanceof PrimResult pr) {
        return p == PrimResult.SETTLED_PRIM ? pr.boxSettled() : orig;
      }
      if (p instanceof Con) {
        return p;
      }
      if (!(p instanceof Thunk)) {
        return orig;
      }
      cur = p;
    }
    return orig;
  }

  /** Acquire-lane twin of {@link #unwrapIfConChainPlain} (verdicts identical). */
  private static Object unwrapIfConChainAcquire(Object orig, Object cur) {
    for (int i = 1; i < 4; i++) {
      // See Note [W287 Single-Read Evaluated Fastpath]: one getAcquire
      // per hop; a settled PrimResult mid-chain boxes from that
      // snapshot (scalar read after the acquire), unsettled keeps orig.
      Object p = STATE_OR_PAYLOAD.getAcquire((Thunk) cur);
      if (cur instanceof PrimResult pr) {
        return p == PrimResult.SETTLED_PRIM ? pr.boxSettled() : orig;
      }
      if (p instanceof Con) {
        return p;
      }
      if (!(p instanceof Thunk)) {
        return orig;
      }
      cur = p;
    }
    return orig;
  }

  /**
   * One-poll settled-{@link Con} peek for speculative captures (See Note
   * [W289 Fused Scalar Publish-Enter and Settled-Con Peek]): the settled
   * value when {@code t}'s first hop already settles on a {@link Con}
   * (direct payload, {@code SETTLED_PRIM} box, or {@code W1_EVALUATED}
   * box), else null. A {@link Thunk}-valued first hop (rare multi-hop
   * chain) falls back to {@link #unwrapIfCon} and answers its Con
   * verdict, so success matches {@code unwrapIfCon(t) instanceof Con}
   * exactly on every shape except the evaluated-{@link ThunkW1} arm,
   * which now peeks its box read-only instead of aborting. The single
   * read is plain under the one single-carrier poll or one
   * {@code getAcquire} pairing with the publisher's release store
   * (INV-RTS-004); scalar reads follow that pairing. Never forces,
   * never mutates.
   */
  static Object settledConPeek(Thunk t) {
    return settledConPeekLane(t, RtsSwitchPoints.isSingleCarrierFast());
  }

  /**
   * Lane-supplied twin of {@link #settledConPeek} (See Note [W290 Fused
   * Enter Claim and Settled-Peek Chain]): the caller already polled the
   * single-carrier lane once (e.g. {@code peekAll} over a capture
   * array), so this peek reads plain under that poll or acquires once
   * (INV-RTS-004 pairing unchanged), and a {@link Thunk}-valued first
   * hop walks hops 2..4 from the snapshot in hand on the same lane —
   * no second poll, no first-hop re-read. Verdicts match the old
   * {@code unwrapIfCon(t) instanceof Con} fallback exactly, including
   * its {@link PrimResult} first-hop stop: a settled-{@code PrimResult}
   * owner (marker box already decoded above) or an unsettled one whose
   * payload is a Thunk answers null instead of chaining, just as
   * {@code unwrapIfCon}'s first-hop {@code PrimResult} arm returned the
   * owner itself. Mid-chain {@code PrimResult} hops keep the chain
   * twins' box-or-original verdicts.
   */
  static Object settledConPeekLane(Thunk t, boolean fast) {
    Object cur = fast ? t.stateOrPayload : STATE_OR_PAYLOAD.getAcquire(t);
    Object c = settledConFromSnapshot(t, cur);
    if (c instanceof Thunk hop) {
      if (t instanceof PrimResult) {
        return null;
      }
      Object u = fast ? unwrapIfConChainPlain(t, hop) : unwrapIfConChainAcquire(t, hop);
      return u instanceof Con ? u : null;
    }
    return c;
  }

  /** Decode one slot snapshot for {@link #settledConPeek} (Thunk = chain fallback). */
  private static Object settledConFromSnapshot(Thunk t, Object cur) {
    if (cur instanceof Con) {
      return cur;
    }
    if (cur == PrimResult.SETTLED_PRIM && t instanceof PrimResult pr) {
      return pr.boxSettled();
    }
    if (cur == ThunkW1.W1_EVALUATED && t instanceof ThunkW1 w1) {
      return w1.boxedW1();
    }
    return cur instanceof Thunk ? cur : null;
  }

  /**
   * Wave 32D: true iff {@link #unwrapIfCon(Object)} settles on a {@link
   * Con}. Used by generated WHNF-conditional guards so evaluated thunks
   * take the inline path exactly like direct constructors.
   */
  public static boolean isWhnfCon(Object x) {
    return unwrapIfCon(x) instanceof Con;
  }

  /**
   * GC-trace accessors (Goal 0024 weak family, U-THUNK-ENV). The slot is
   * written once (knot-tying, then immutable) and never mutated afterwards
   * except by clearing on final publish, so the live views are safe to
   * read at a GC safe point; callers must neither mutate nor retain them
   * past the pass. {@link #blackholeOwner} is a plain read of the claim,
   * valid only at a safe point (single-cap pass first).
   */
  public Object[] refs() {
    Object s = slot0;
    if (s instanceof EnvBase eb) {
      return eb.refsCopy();
    }
    if (s != null) {
      return new Object[] {s};
    }
    return EMPTY_REFS;
  }

  public long[] words() {
    Object s = slot0;
    if (s instanceof EnvBase eb) {
      return eb.wordsCopy();
    }
    return EMPTY_WORDS;
  }

  /**
   * Number of captured reference-lane variables (mirrors {@link Con#refCount}).
   * Zero-allocation on every shape.
   */
  public int refCount() {
    Object s = slot0;
    if (s instanceof EnvBase eb) {
      return eb.refCount();
    }
    return s == null ? 0 : 1;
  }

  /**
   * Captured reference-lane variable {@code i} (mirrors {@link Con#ref}).
   * Throws {@link IndexOutOfBoundsException} when this shape carries no
   * {@code i}-th reference. Zero-allocation.
   */
  public Object refAt(int i) {
    Object s = slot0;
    if (s instanceof EnvBase eb) {
      return eb.refAt(i);
    } else if (s != null && i == 0) {
      return s;
    }
    throw noRefField(i);
  }

  /**
   * Number of captured word-lane variables (mirrors {@link Con#wordCount}).
   * Zero-allocation.
   */
  public int wordCount() {
    Object s = slot0;
    if (s instanceof EnvBase eb) {
      return eb.wordCount();
    }
    return 0;
  }

  /**
   * Captured word-lane variable {@code i} (mirrors {@link Con#word}).
   * Throws {@link IndexOutOfBoundsException} when this shape carries no
   * {@code i}-th word. Zero-allocation.
   */
  public long wordAt(int i) {
    Object s = slot0;
    if (s instanceof EnvBase eb) {
      return eb.wordAt(i);
    }
    throw noWordField(i);
  }

  /**
   * Load the captured environment onto the fiber registers on entry. The
   * claim already installed the owner in the multiplexed slot; the
   * environment rides along in {@link #slot0} untouched, so an owner-death
   * revert back to UNEVALUATED keeps it intact for the next claimant and
   * only a final non-revert {@link #publish} clears it (INV-HEAP-002).
   */
  void loadEnv(Fiber f) {
    Object s = slot0;
    if (s instanceof EnvBase eb) {
      eb.loadInto(f);
    } else if (s != null) {
      f.r[0] = s;
    } else {
      f.r[0] = null;
    }
  }

  /** Release the captured environment slot on final publish (INV-HEAP-002). */
  void clearEnv() {
    slot0 = null;
  }

  public Fiber blackholeOwner() {
    Object cur = stateOrPayload;
    if (cur instanceof Fiber f) {
      return f;
    }
    if (cur instanceof ContendedBlackhole cb) {
      return cb.owner;
    }
    return null;
  }

  /**
   * P7-3: acquire-read variant of {@link #blackholeOwner} for the
   * peek-without-forcing path ({@link ShadowEvalContext}): pairs with the
   * publisher's release store, so a debugger inspecting a running fiber's
   * blackhole observes a coherent owner instead of a torn plain read. The
   * carrier itself is safely published (its owner/displaced fields are
   * written before the release CAS that installs it), so the plain owner
   * read behind the acquire is coherent.
   * Returns null unless the slot holds a black hole, exactly like {@link
   * #blackholeOwner}.
   */
  public Fiber blackholeOwnerAcquire() {
    Object cur = STATE_OR_PAYLOAD.getAcquire(this);
    if (cur instanceof Fiber f) {
      return f;
    }
    if (cur instanceof ContendedBlackhole cb) {
      return cb.owner;
    }
    return null;
  }

  /**
   * P7-3: acquire-read blackhole test for the peek path: true exactly when
   * the slot currently holds a black hole (owned or contended carrier).
   */
  boolean isBlackholedAcquire() {
    Object cur = STATE_OR_PAYLOAD.getAcquire(this);
    return cur instanceof Fiber || cur instanceof ContendedBlackhole;
  }

  /**
   * Test/harness: CAS claim without running the body. Installs a
   * waiter-less {@link ContendedBlackhole} marker with a null owner, so
   * {@link #blackholeOwner()} stays null and {@link #payload()} stays null
   * exactly like the old owner-less claim; LOW-1 self-detection needs a
   * real {@link #enter}.
   */
  boolean tryClaimForTest() {
    return STATE_OR_PAYLOAD.compareAndSet(this, UNEVAL_SENTINEL, new ContendedBlackhole());
  }

  /**
   * Wave 33D: package-private single-word CAS claim for {@link
   * ApplyBootstrap}'s unevaluated-thunk PIC target: installs the claiming
   * fiber exactly like the enter path's claim, so at most one claimant
   * evaluates. False when already claimed or settled (the caller falls back
   * to the normal apply path).
   */
  boolean tryClaimUnevaluated(Fiber f) {
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      if (stateOrPayload == UNEVAL_SENTINEL) {
        stateOrPayload = f;
        // Post-G/H phase attribution: the black-hole claim was won.
        RtsCounters.bumpBlackholeClaim();
        return true;
      }
      return false;
    }
    boolean won = STATE_OR_PAYLOAD.compareAndSet(this, UNEVAL_SENTINEL, f);
    if (won) {
      // Post-G/H phase attribution: the black-hole claim was won.
      RtsCounters.bumpBlackholeClaim();
    }
    return won;
  }

  /** Test/harness: push the UPDATE frame and point {@code f} at the body. */
  void installUpdateFrameForTest(Fiber f) {
    if (!f.reserve(0, 2)) {
      throw new IllegalStateException(f.faultMessage());
    }
    f.pushR(this);
    f.pushInfo(ThunkUpdate.frame());
    CausalJfrTelemetry.onManualUpdatePush(f, this);
    f.r[0] = null;
  }

  /**
   * Litmus L1 / Rc4 torn-publication plant: plain-store the
   * INDIRECTION-without-payload state (a {@code null} slot decodes as
   * {@link #INDIRECTION} with a null payload), then plain-store the value.
   * A matched racing observer can observe the torn middle. Deliberately
   * bypasses every release: it plants the torn window the real
   * single-release publish can never produce.
   *
   * <p>The spin between the stores widens the torn window back to the old
   * release-store scale: two back-to-back plain stores retire ~1ns apart,
   * far narrower than the matched observer's plain/acquire read pair, so an
   * unmodified two-store plant would (and did) tear ~never. The window
   * width is a plant-sensitivity control only; the real publish is a
   * single store and never tears at any width.
   */
  void plantPublishStateBeforePayload(Object value) {
    stateOrPayload = null;
    for (int i = 0; i < 64; i++) {
      Thread.onSpinWait();
    }
    stateOrPayload = value;
  }

  /**
   * Litmus L1 / Rc4 plant observer: plain slot read decoded to the state.
   * Paired with {@link #plantPublishStateBeforePayload} (both plain).
   */
  int plantStatePlain() {
    return decodeState(stateOrPayload);
  }

  /** Litmus L4: owner-death revert BLACKHOLE → UNEVALUATED (ADR 0013). */
  boolean revertOwnerDeathForTest() {
    Object cur = STATE_OR_PAYLOAD.getAcquire(this);
    if (cur instanceof Fiber || cur instanceof ContendedBlackhole) {
      return STATE_OR_PAYLOAD.compareAndSet(this, cur, UNEVAL_SENTINEL);
    }
    return false;
  }

  /** Litmus / harness: clear waiters without publishing (isolation). */
  void clearWaitersForTest() {
    synchronized (RtsLock.LOCK) {
      drainWaitersLocked();
    }
  }

  /**
   * Drain parked waiters; caller must hold {@link RtsLock#LOCK}. Returns the
   * drained list, or null when no waiter can exist (uncontended slot).
   */
    List<Waiter> drainWaitersLocked() {
    // W189-05: acquire-read under RtsLock so the drain pairs with lock-free
    // release publishers on the fast path (INV-RTS-004), exactly like the
    // parkWaiter and revertBlackhole reads under the same lock.
    Object cur = STATE_OR_PAYLOAD.getAcquire(this);
    if (cur instanceof ContendedBlackhole cb && cb.waiters != null && !cb.waiters.isEmpty()) {
      List<Waiter> ws = new ArrayList<>(cb.waiters);
      cb.waiters.clear();
      return ws;
    }
    return null;
  }

  @Override
  public Interruptibility interruptibility() {
    return Interruptibility.UNINTERRUPTIBLE;
  }

  @Override
  public void link(Fiber fiber, WaitEdge edge) {
    // Caller holds RtsLock.LOCK (Fiber.park from parkWaiter). A raced
    // publish/revert cannot happen here in practice — every slot mutation
    // out of BLACKHOLE needs the same lock, and the lock-free claim CASes
    // only target non-blackhole slots — but tolerate it anyway: the
    // parkWaiter recheck below re-resolves a published or reverted slot and
    // self-resumes, so no wakeup can be lost by dropping the link.
    // W189-05: acquire-read under RtsLock (INV-RTS-004; see drainWaitersLocked).
    Object cur = STATE_OR_PAYLOAD.getAcquire(this);
    if (!(cur instanceof ContendedBlackhole cb)) {
      return;
    }
    if (cb.linking == null || cb.linking.fiber != fiber || cb.linking.edge != edge) {
      throw new IllegalStateException("Thunk.link without park staging");
    }
    if (cb.waiters == null) {
      cb.waiters = new ArrayList<>();
    }
    cb.waiters.add(cb.linking);
  }

  @Override
  public CancelResult cancel(Fiber fiber, Object token) {
    synchronized (RtsLock.LOCK) {
      boolean removed = unlink(fiber, token);
      if (removed) {
        return CancelResult.REMOVED;
      }
      // LOW-2 (R3-1): a posted-but-unapplied scheduler wake completed
      // the wait (freeze §3.3), so report LOST, not REMOVED. Stateless: a
      // real park always sets waitToken and is only unlinked by a wake or
      // a won cancel, so blockedOn + waitToken still set means the wake is
      // in flight. A null token matches any in-flight wake for this
      // fiber. Hand pins set no token, so they still reach REMOVED below.
      // No per-fiber record is retained (the old map kept every waiter
      // for the life of the thunk).
      if (fiber.blockedOn == this
          && fiber.waitToken != null
          && (token == null || fiber.waitToken == token)) {
        return CancelResult.LOST;
      }
      // Hello compat: hand-planted harness pins (DO-6/TD-6) set blockedOn
      // without link. BH-2 clobber is closed by postWake writing nothing,
      // so REMOVED here cannot corrupt r0.
      if (fiber.blockedOn == this) {
        return CancelResult.REMOVED;
      }
      return CancelResult.LOST;
    }
  }

  private boolean unlink(Fiber fiber, Object token) {
    // W189-05: acquire-read under RtsLock (INV-RTS-004; see drainWaitersLocked).
    Object cur = STATE_OR_PAYLOAD.getAcquire(this);
    if (!(cur instanceof ContendedBlackhole cb) || cb.waiters == null) {
      return false;
    }
    for (Iterator<Waiter> it = cb.waiters.iterator(); it.hasNext();) {
      Waiter w = it.next();
      if (w.fiber == fiber && (token == null || w.edge == token)) {
        it.remove();
        return true;
      }
    }
    return false;
  }

  /**
   * Publish {@code value} as the thunk's result. Caller must be the claim
   * owner, except that the linker publishes unclaimed factory link holders
   * (RTS-owned factory per XR-6). The store is a single release (R3F-4:
   * pairs with the reader's {@code STATE_OR_PAYLOAD.getAcquire}); the
   * multiplexed slot makes state and payload atomically one reference, so
   * observers can never see INDIRECTION with a stale payload.
   *
   * <p>Waiter-affecting work runs under {@link RtsLock#LOCK}: waiters are
   * drained from the displaced black hole before the store, so a publish
   * can never orphan a concurrently linked waiter. Collision values (a raw
   * {@link Fiber} or {@code null} published as a Haskell value in synthetic
   * unit tests) are wrapped in a {@link BoxedPayload} and round-trip
   * through {@link #payload()}.
   * See Note [Thunk Single-Word Claim-Publish-Revert].
   *
   * <p>W20-3 lock-free fast path: while the slot still holds the bare
   * claiming {@link Fiber}, no {@link ContendedBlackhole} was ever installed
   * and zero waiters exist, so the value publishes with a single
   * release-ordered CAS ({@code f -> v}, ADR 0013 L1: pairs with the
   * reader's {@code STATE_OR_PAYLOAD.getAcquire}; state and payload stay
   * atomically one reference, so observers can never see INDIRECTION with a
   * stale payload) and no {@link RtsLock#LOCK}. The CAS fails atomically
   * when a concurrent contender installed the black hole first (or a
   * concurrent publisher won): the locked slow path then drains and wakes
   * exactly as before (L3, no lost wakeup). Safe on any carrier count: the
   * CAS is the linearization point, so a lost fast CAS always retries under
   * the lock the contender's link holds. An evaluated-{@link Thunk} value
   * is first reduced by {@link #unwrapWhnfDeepPlain} so the slot never points to a
   * {@code Thunk}.
   *
   * <p>Zero-CAS single-carrier lane (WO-NOFIB-D): while {@link
   * RtsSwitchPoints#isSingleCarrierFast()} holds, the same bare-{@link Fiber}
   * check publishes with a plain store and no CAS or release fence. On the
   * single carrier no other thread can install a {@link ContendedBlackhole},
   * so the bare fiber structurally means zero waiters (L3 vacuous) and the
   * plain store cannot orphan a waiter; anything else (a contended black
   * hole from same-capability two-fiber contention, a revert race) falls
   * through to the locked slow path exactly as before.
   *
  * <p>INV-HEAP-002: the captured environment is semantically unreachable
   * once an indirection is published (reachability follows the payload for
   * INDIRECTION; gate primops refuse non-UNEVALUATED thunks), so the lanes
   * the shape actually holds are released for the lifetime of this
   * indirection cell. Clearing is uniform across values, raises, and
   * {@link ApStack} suspensions: a suspended computation resumes from the
   * {@link ApStack} frames, never from the thunk environment, and an
   * owner-death revert over a suspension restores INDIRECTION rather than
   * re-running the body — so no path reads the environment after a publish.
   * (An owner-death revert to {@link #UNEVALUATED} only ever runs over a
   * never-published black hole, whose environment is intact.)
   */
  public void publish(Object value) {
    // Wave 33O: Con and Pap are already settled WHNF and never collide with
    // internal slot sentinels (boxIfNeeded is identity), so skip unwrapWhnfDeep
    // and out-of-line publishGeneral on both Con and PAP-producing thunks.
    if (value instanceof Con || value instanceof Pap) {
      if (RtsSwitchPoints.isSingleCarrierFast()) {
        // Zero-CAS update: on the single carrier no contender can have
        // installed a ContendedBlackhole, so a bare-Fiber slot means zero
        // waiters (L3 vacuous) and the plain store cannot orphan anyone.
        if (stateOrPayload instanceof Fiber) {
          stateOrPayload = value;
          clearEnv();
          return;
        }
        slowPublish(value);
        return;
      }
      Object cur = STATE_OR_PAYLOAD.getAcquire(this);
      if (cur instanceof Fiber && STATE_OR_PAYLOAD.compareAndSet(this, cur, value)) {
        clearEnv();
        return;
      }
      slowPublish(value);
      return;
    }
    publishGeneral(value);
  }

  // B3 (See Note [B3 Thunk Entry Indirection Collapse]): single
  // speculation poll for the general publish path. The old shape polled
  // isSingleCarrierFast twice per publish — once inside the old
  // unwrapWhnfDeep chain walk, once here for the slot read. One poll now
  // selects both the walk lane (Plain/Acquire twin) and the slot lane, so
  // the chain verdicts and the witness read share the same lane decision
  // (identical verdicts on both lanes; no safepoint, lock, or blocking
  // call sits between the poll and the last plain read, so the
  // single-carrier widening discipline carries over unchanged).
  private void publishGeneral(Object value) {
    boolean fast = RtsSwitchPoints.isSingleCarrierFast();
    Object v = boxIfNeeded(fast ? unwrapWhnfDeepPlain(value) : unwrapWhnfDeepAcquire(value));
    Object cur = fast ? stateOrPayload : STATE_OR_PAYLOAD.getAcquire(this);
    if (cur instanceof Fiber
        && !(v instanceof Thunk)
        && !(v instanceof Fiber)
        && !(v instanceof ContendedBlackhole)) {
      if (fast) {
        stateOrPayload = v;
        clearEnv();
        return;
      }
      if (STATE_OR_PAYLOAD.compareAndSet(this, cur, v)) {
        clearEnv();
        return;
      }
    }
    slowPublish(v);
  }

  /**
   * Locked publish slow path: drains waiters from the displaced black hole
   * before the single release store, then wakes them. Last writer wins
   * among concurrent updaters (duplicate evaluation, resumed async
   * suspensions).
   */
  private void slowPublish(Object v) {
    List<Waiter> ws;
    synchronized (RtsLock.LOCK) {
      ws = drainWaitersLocked();
      STATE_OR_PAYLOAD.setRelease(this, v);
      clearEnv();
      if (ws != null) {
        for (Waiter w : ws) {
          postWake(w);
        }
      }
    }
  }

  /**
   * A published re-raise closure (W7-3; GHC {@code raiseExceptionHelper}).
   * Entering a thunk updated with one raises the stored exception instead
   * of re-running the body.
   */
  static final class RaiseClosure {
    private final HsException exception;

    RaiseClosure(HsException exception) {
      if (exception == null) {
        throw new NullPointerException("raise closure requires an exception");
      }
      this.exception = exception;
    }

    HsException exception() {
      return exception;
    }
  }

  /**
   * Publish a synchronous failure as the thunk's result (W7-3). The thunk
   * becomes {@link #INDIRECTION} over a {@link RaiseClosure}: the owner and
   * every woken waiter re-raise the same exception; the body never re-runs.
   * Like {@link #publish}, this is a blind store: among concurrent updaters
   * (duplicate evaluation, resumed async suspensions) the last writer wins.
   * A raise is final, so the captured environment is released.
   */
  public void publishRaise(HsException ex) {
    publish(new RaiseClosure(ex));
  }

  /**
   * Publish an {@link ApStack} as the thunk result after asynchronous
   * interruption (Goal 0008). Waiters wake exactly once; the body is not
   * reverted to {@link #UNEVALUATED}. Like every publish this releases the
   * captured environment (the suspension resumes from its own frames); a
   * later owner-death revert restores INDIRECTION over the intact
   * suspension rather than re-running the body.
   */
  public void publishApStack(ApStack ap) {
    publish(ap);
  }

  /**
   * Enter this thunk on {@code f}. Convention: the thunk reference is in
   * {@code f.r[0]} on {@link Abi#ENTER}. Returns the next dispatcher status.
   */
  public int enter(Fiber f) {
    // See Note [W290 Fused Enter Claim and Settled-Peek Chain] below:
    // one lane poll + one slot read for the whole dispatch; the
    // unevaluated arm claims from this snapshot+lane instead of
    // re-polling/re-reading inside claimUnevaluated.
    boolean fast = RtsSwitchPoints.isSingleCarrierFast();
    Object cur = fast ? stateOrPayload : STATE_OR_PAYLOAD.getAcquire(this);
    if (cur == UNEVAL_SENTINEL) {
      return claimUnevaluatedFrom(f, cur, fast);
    }
    if (cur instanceof Con || cur instanceof Pap) {
      f.r[0] = cur;
      return Abi.RETURN;
    }
    if (cur instanceof Fiber || cur instanceof ContendedBlackhole) {
      return parkWaiter(f);
    }
    return enterIndirectee(f, cur);
  }

  /*
   * Note [W290 Fused Enter Claim and Settled-Peek Chain]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every enter site (base, ThunkW1.evalW1/enter, PrimResult.forceLong/
   * enter) used to pay slotAcquire (one isSingleCarrierFast poll plus
   * one read) and then, on the unevaluated arm, claimUnevaluated paid
   * a SECOND poll plus a re-read (fast lane) before the plain store or
   * CAS. The fused claim below takes the caller's snapshot+lane: with
   * telemetry off (the hot case) the snapshot is still fresh (only
   * local decodes sat between poll/read and the claim, no lock,
   * blocking call, or safepoint-bearing call), so the fast lane
   * rechecks with one plain load and stores plain, and the acquire
   * lane goes straight to the same CAS(UNEVAL -> f) linearization —
   * one poll saved per claim on both lanes (INV-RTS-004: the CAS /
   * publisher-release pairing is untouched; single-carrier widening
   * discipline identical to claimUnevaluated's). When telemetry IS
   * enabled its pre-claim call may stale the snapshot/lane, so the
   * fused claim re-decides lane+slot exactly like the old
   * claimUnevaluated post-gate body (telemetry still runs exactly
   * once, verdicts bit-identical). settledConPeek likewise stops
   * re-entering unwrapIfCon on a Thunk-valued first hop (a second
   * poll plus a first-hop re-read): it walks hops 2..4 from the
   * snapshot it already holds, on its one lane, preserving
   * unwrapIfCon's PrimResult first-hop verdict (see settledConPeek).
   * peekAll hoists the same lane poll over a whole capture array.
   * 100% general-purpose: fires on slot shape only (INV-QUAL-006);
   * no explicit-stack state touched (INV-STACK-001..005).
   */
  int claimUnevaluatedFrom(Fiber f, Object cur, boolean fast) {
    if (CausalJfrTelemetry.isEnabledFast()) {
      int pre = CausalJfrTelemetry.checkPreClaimDepth(f, this);
      if (pre != Abi.CONTINUE) {
        return pre;
      }
      // Telemetry call ran: snapshot/lane may be stale, so re-decide
      // exactly like claimUnevaluated's post-gate body (still one
      // telemetry verdict for this claim, as before).
      if (RtsSwitchPoints.isSingleCarrierFast()) {
        if (stateOrPayload == UNEVAL_SENTINEL) {
          stateOrPayload = f;
          return beginEvaluation(f);
        }
        return Abi.ENTER;
      }
      return STATE_OR_PAYLOAD.compareAndSet(this, UNEVAL_SENTINEL, f)
          ? beginEvaluation(f)
          : Abi.ENTER;
    }
    if (fast) {
      // cur == UNEVAL_SENTINEL from the caller's fresh snapshot; the
      // plain recheck guards the store with no call in between (the
      // telemetry-off gate above is a folded poll, no slot writer).
      if (stateOrPayload == UNEVAL_SENTINEL) {
        stateOrPayload = f;
        return beginEvaluation(f);
      }
      return Abi.ENTER;
    }
    return STATE_OR_PAYLOAD.compareAndSet(this, UNEVAL_SENTINEL, f)
        ? beginEvaluation(f)
        : Abi.ENTER;
  }

  /**
   * Claim an unevaluated thunk: a plain store on the registered
   * single-capability carrier, otherwise a single-word {@code compareAndSet}
   * of the multiplexed slot from {@code UNEVAL_SENTINEL} to {@code f}.
   * Returns the post-claim dispatcher status, or {@link Abi#ENTER} to retry
   * when a concurrent claimant won.
   *
   * <p>Zero-CAS single-carrier fast path (WO-NOFIB-D): while {@link
   * RtsSwitchPoints#isSingleCarrierFast()} holds, a plain check plus a
   * plain store claims the thunk with no {@code compareAndSet}. The branch
   * is sound by the widening discipline (see the class javadoc): the guard
   * includes the carrier-thread identity, it holds no poll, lock, or
   * blocking call between the guard read and the store, and every widening
   * invalidation runs at a global safepoint before any concurrent contender
   * can touch the slot. The single-word CAS fallback keeps L2/L5
   * single-evaluation atomic on every non-fast path. A lost fast check (or
   * any lost CAS) returns {@link Abi#ENTER} to re-resolve: a self-blackhole
   * still raises {@code <<loop>>} via {@link #parkWaiter}, and a published
   * value is shared via {@link #enterIndirectee}.
   * See Note [Thunk Single-Word Claim-Publish-Revert].
   */
    int claimUnevaluated(Fiber f) {
    // M1: enforce the causal space-leak limit BEFORE the blackhole claim
    // CAS. On abort no blackhole is ever published (ADR 0013 L3/L4: no
    // waiter can exist, no revert needed); the raise unwinds the enclosing
    // update frames, each reverting cleanly. Callers funnel through
    // enter(), whose contract already returns arbitrary dispatcher statuses
    // (RAISE included: reserveFailed already produced non-CONTINUE here).
    // The outer gate skips the call entirely while telemetry is off:
    // checkPreClaimDepth returns CONTINUE immediately when disabled, so the
    // verdict is identical and the hot claim path saves one call.
    if (CausalJfrTelemetry.isEnabledFast()) {
      int pre = CausalJfrTelemetry.checkPreClaimDepth(f, this);
      if (pre != Abi.CONTINUE) {
        return pre;
      }
    }
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      if (stateOrPayload == UNEVAL_SENTINEL) {
        stateOrPayload = f;
        return beginEvaluation(f);
      }
      return Abi.ENTER;
    }
    if (!STATE_OR_PAYLOAD.compareAndSet(this, UNEVAL_SENTINEL, f)) {
      return Abi.ENTER;
    }
    return beginEvaluation(f);
  }

  /**
   * Wave 32B / Wave 33O: whether the bounded direct-forcing path may run.
   * Kill switch {@code -Dghcjvm.rts.directThunkForce} (default {@code true}).
   * Under {@link #FAST_RUNTIME} (both {@code ghcjvm.fastRuntime} and packaged /
   * NoFib {@code ghcjvm.allowUserFfi} launches), production reads go through
   * {@code static final INVOKER_DIRECT_THUNK_FORCE.invokeExact()} (same W21-5
   * {@link MutableCallSite} pattern as {@link RtsSwitchPoints}), which C2 and
   * GraalVM 25 fold to zero instructions while valid; {@link
   * #refreshDirectThunkForceFlag} updates and syncs the call site for in-JVM
   * test toggles.
   */
  private static volatile boolean directThunkForceCached =
      Boolean.parseBoolean(System.getProperty("ghcjvm.rts.directThunkForce", "true"));

  private static final MutableCallSite MCS_DIRECT_THUNK_FORCE =
      new MutableCallSite(MethodHandles.constant(boolean.class, directThunkForceCached));

  private static final MethodHandle INVOKER_DIRECT_THUNK_FORCE =
      MCS_DIRECT_THUNK_FORCE.dynamicInvoker();

  public static void refreshDirectThunkForceFlag() {
    boolean next =
        Boolean.parseBoolean(System.getProperty("ghcjvm.rts.directThunkForce", "true"));
    directThunkForceCached = next;
    MCS_DIRECT_THUNK_FORCE.setTarget(MethodHandles.constant(boolean.class, next));
    MutableCallSite.syncAll(new MutableCallSite[] {MCS_DIRECT_THUNK_FORCE});
  }

  private static boolean directThunkForceEnabled() {
    if (FAST_RUNTIME) {
      try {
        return (boolean) INVOKER_DIRECT_THUNK_FORCE.invokeExact();
      } catch (Throwable t) {
        return directThunkForceCached;
      }
    }
    return Boolean.parseBoolean(System.getProperty("ghcjvm.rts.directThunkForce", "true"));
  }

  /**
   * Wave 33E Pillar 1: bound on iterative {@link Abi#CONTINUE} tail transfers
   * inside the direct forcers below. Stream tail thunks return {@code
   * CONTINUE} (with {@code f.next} set) instead of {@code RETURN}; each
   * {@code CONTINUE} step runs iteratively in the same Java frame while the
   * direct grant is already held, so Java-stack growth stays zero
   * (INV-STACK-001..005). Gated per step on {@link Apply#drainGateOpen} and
   * {@code f.fuel > 1}; any non-{@code CONTINUE} status exits immediately
   * and is handled exactly like a direct single-step result.
   */
  static final int MAX_CONTINUE_STEPS = 8;

  /**
   * Wave 33E / Wave 33O: run a {@link Code} body, returning immediately with
   * zero {@link Capability} loads/stores when the thunk finishes in one step
   * ({@code st != Abi.CONTINUE}), and delegating multi-step tail transfers to
   * {@link #drainBoundedContinue} so callers keep a tiny bytecode footprint.
   */
  static int runBodyBoundedContinue(Fiber f, Code code, int label, int expectedDepth) {
    int st = code.run(label, f);
    if (st != Abi.CONTINUE) {
      return st;
    }
    return drainBoundedContinue(f, expectedDepth);
  }

  /**
   * Wave 33E / Wave 33O: {@link java.lang.invoke.MethodHandle} variant of
   * {@link #runBodyBoundedContinue} for the {@code ApplyBootstrap} direct-thunk
   * forcers.
   */
  static int runMhBoundedContinue(Fiber f, MethodHandle thunkMh, int expectedDepth)
      throws Throwable {
    int st = (int) thunkMh.invokeExact(f);
    if (st != Abi.CONTINUE) {
      return st;
    }
    return drainBoundedContinue(f, expectedDepth);
  }

  private static int drainBoundedContinue(Fiber f, int expectedDepth) {
    Capability cap = f.mountedCap;
    int savedBudget = cap != null ? cap.tailBudget : 0;
    int st = Abi.CONTINUE;
    for (int cont = 0;
        st == Abi.CONTINUE
            && cont < MAX_CONTINUE_STEPS
            && f.directDepth <= 2
            && f.stackDepthRefs() == expectedDepth
            && Apply.drainGateOpen(f)
            && f.fuel > 1;
        cont++) {
      Info nxt = f.next;
      if (nxt == null) {
        break;
      }
      if (cap != null) {
        cap.tailBudget = savedBudget > 0 ? Capability.TAIL_BUDGET : 8;
      }
      st = nxt.code.run(nxt.label, f);
    }
    if (cap != null && st != Abi.BLOCK) {
      cap.tailBudget = savedBudget;
    }
    return st;
  }

  /**
   * Note [W280 Direct-Force Inline Budget]: shared gate prefix and
   * settled-stack predicate of the three direct-force loops
   * ({@link #forceDirect}, {@link #forceForApplyDirect},
   * {@link #enterForCaseReturnSlow}). Pure code motion: the gate keeps
   * its short-circuit order among the shared predicates (the caller-side
   * {@code instanceof} test and grant acquisition stay in the caller, in
   * their original relative order), and the settled predicate is the
   * verbatim depth/top/drain/fuel conjunction. The multiplexed slot is
   * still read only through {@link #slotAcquireOf} (one
   * {@code getAcquire} pairing with the publisher's release store on the
   * multi-carrier lane, INV-RTS-004 unchanged); no safe point, lock, or
   * Java-stack state is introduced (INV-STACK-001/002/003 unchanged).
   * Outlining the pair brings each hot loop comfortably under C2/Graal
   * {@code FreqInlineSize} (325 B) so generated callers can inline them.
   */
  public static boolean directForceGateClosed(Fiber f) {
    return CausalJfrTelemetry.isEnabledFast()
        || !directThunkForceEnabled()
        || !FAST_RUNTIME
        || !Apply.drainGateOpen(f)
        || f.fuel <= 2;
  }

  /**
   * Non-parking twin of {@link #directForceGateClosed} for callers
   * inside a {@code ByteArray} fast epoch (see
   * {@link Apply#drainGateOpenNoLock}): the full gate is hoisted
   * before the epoch is entered, and inside only lock-free legs are
   * re-read per element -- the causal-tracking and direct-force
   * call-site flags (mutable-call-site reads; the direct-force leg
   * short-circuits on {@code !FAST_RUNTIME} before its
   * property-backed lane, which the hoisted full gate has already
   * declined on) and the fuel leg, which the bounded-tail debits
   * move. Closing here fails closed exactly like the full gate.
   */
  static boolean directForceGateClosedNoLock(Fiber f) {
    return CausalJfrTelemetry.isEnabledFast()
        || !FAST_RUNTIME
        || !directThunkForceEnabled()
        || !Apply.drainGateOpenNoLock(f)
        || f.fuel <= 2;
  }

  /**
   * Note [Strict Fold Ready Gate]: per-iteration gate for the generated
   * strict-list-fold loop (see the peer emission site in the compiler).
   * The caller re-checks this predicate before every iteration and
   * deopts to the original worker closure at the current list and
   * accumulator the moment it returns false, so every observation or
   * unsafe transition is a fast exit, never a fault.
   *
   * <p>Pure predicate: reserves nothing, debits no fuel, and mutates no
   * fiber state (in particular it never calls a {@code tryEnter*}
   * grant, whose fuel-zeroing arm would be a debit). The generated loop
   * keeps normal nursery/allocation charges for each committed step and
   * debits fuel itself per committed iteration; strictFoldReady only
   * decides whether the next iteration may start. Legs, cheapest first:
   * {@code fuel > 8} headroom so one committed iteration plus the exit
   * reconstruction always fit before the dispatcher safe point; the
   * summary poll word plus the debugger-owned {@code debugStepping}
   * mark and any in-flight {@code raised} exception; the shared
   * {@link #directForceGateClosed} prefix (telemetry, direct-force
   * enablement, {@code FAST_RUNTIME}, and {@link Apply#drainGateOpen}:
   * checking, delivering, allocation-limit, skip-poll, deferred async,
   * and the pending-async speculation probe); the shallow direct depth
   * of {@link #drainBoundedContinue}, keeping the fold inside the one
   * core direct call with zero Java recursion (INV-STACK-001..005); the
   * authoritative mounted-capability inbox flag, failing closed for a
   * scheduled-but-unmounted fiber whose poll word is only a hint
   * (INV-RTS-002/004); and finally current-segment headroom via
   * {@link Fiber#canReserveFast}{@code (0, 4)}, so an insufficient
   * segment deopts before any spill or growth is forced.
   */
  public static boolean strictFoldReady(Fiber f) {
    if (f == null
        || f.fuel <= 8
        || f.pollFlags != 0
        || f.debugStepping
        || f.raised != null) {
      return false;
    }
    if (directForceGateClosed(f)) {
      return false;
    }
    if (f.directDepth > 2) {
      return false;
    }
    Capability cap = f.mountedCap;
    if (cap != null) {
      if (cap.inboxPending) {
        return false;
      }
    } else if (f.scheduled) {
      return false;
    }
    return f.canReserveFast(0, 4);
  }

  /**
   * Note [Strict Fold Apply Ready Headroom]: additional no-spill reserve
   * gate for the eager nested continuation application that follows a
   * strict-fold iteration (See Note [Strict Fold Ready Gate] above). A
   * folded application is not covered by that gate's
   * {@link Fiber#canReserveFast}{@code (0, 4)} segment check alone: after
   * evaluation it makes an eager nested continuation call whose captures
   * must still fit the current segment outright. Callers therefore check this predicate only
   * after {@link #strictFoldReady} has passed and deopt to the original
   * worker closure when it returns false, rather than spilling or growing
   * mid-application.
   *
   * <p>This is a pure additional predicate: it reserves nothing, debits no
   * fuel, mutates no fiber state, and deliberately rechecks none of the
   * base gate's fuel, poll, debugger, async, depth, or inbox legs. Its
   * sole verdict is whether the current segment can hold the conservative
   * {@code (8, 8)} reserve outright via {@link Fiber#canReserveFast};
   * {@code null} fails closed.
   *
   * <p>Headroom proof, by upper bounds padded to eight slots per lane:
   * the word lane covers at most three scalar word captures, with the
   * remaining slots as slack for the single application's word
   * temporaries; the reference lane covers at most four reference inputs
   * plus the argument continuation and the saved continuation plus the
   * one closure/forwarder reference being applied, seven slots in total
   * and so within the bound of eight. Exactly one such
   * closure/forwarder application is covered, not a loop. The covered
   * application path is charged three fuel in total by its constituent
   * operations, in addition to the dynamic {@code I#} charges applied by
   * those primitives when they execute; this predicate takes neither
   * charge itself, and the fuel headroom remains the base gate's
   * {@code fuel > 8} leg.
   */
  public static boolean strictFoldApplyReady(Fiber f) {
    return f != null && f.canReserveFast(8, 8);
  }

  /** Verbatim settled-stack conjunction; see Note [W280 Direct-Force Inline Budget]. */
  private static boolean settledStackIntact(Fiber f, Info expectedTop, int expectedDepth) {
    return f.stackDepthRefs() == expectedDepth
        && f.topInfo() == expectedTop
        && Apply.drainGateOpen(f)
        && f.fuel > 1;
  }

  /**
   * Wave 32A: bounded direct forcing of a case scrutinee, called from the
   * {@code CaseE} slow path immediately after the caller has pushed its
   * {@code expectedReturnInfo} continuation frame
   * ({@code expectedReturnDepth == f.stackDepthRefs()} on entry).
   *
   * <p>ADR 0013 L1&ndash;L5, INV-STACK-001..005, INV-RTS-001..004: no unique
   * live Haskell state ever exists only in Java frames. The single {@link
   * Fiber#tryEnterDirect} grant bounds Java-stack nesting ({@link
   * Fiber#MAX_DIRECT_DEPTH}); every thunk body runs as a bounded leaf Java
   * call that returns before the next step, so chains of any length keep the
   * Java stack flat while the explicit fiber stack carries the semantics.
   *
   * <p>Return convention: {@link Integer#MIN_VALUE} iff {@code scrut}
   * evaluated synchronously to a {@link Con} instance, all pushed {@link
   * ThunkUpdate} frames were popped and published cleanly,
   * {@code expectedReturnInfo} is still on top of the explicit stack at
   * {@code expectedReturnDepth}, the drain gate is open with fuel left, and
   * this method has already popped {@code expectedReturnInfo}, consumed one
   * unit of fuel, released the direct grant, and placed the resulting
   * {@code Con} in {@code f.r[0]} (the caller resumes inline without
   * bouncing). Every other outcome is a standard {@link Abi} status for the
   * dispatcher loop with the explicit stack left 100% valid.
   *
   * <p>On {@link Abi#BLOCK} the grant is deliberately <em>not</em> released:
   * {@link Fiber#park} already reset the direct depth and post-park touching
   * of the fiber is prohibited. Every other exit path (including a leaking
   * {@link Throwable}, which is fatal) releases exactly one grant.
   */
  public static int forceDirect(Fiber f, Object scrut, Info expectedReturnInfo, int expectedReturnDepth) {
    if (directForceGateClosed(f)
        || !(scrut instanceof Thunk root)
        || !f.tryEnterThunkDirect()) {
      f.r[0] = scrut;
      return Abi.ENTER;
    }
    try {
      Thunk cur = root;
      for (int step = 0; step < 4; step++) {
        Object raw = slotAcquireOf(cur);
        if (raw != UNEVAL_SENTINEL) {
          if (raw instanceof Con) {
            // W294: one folded leave/r0/return tail (was duplicated per
            // arm); the intact pop still precedes the leave, and the
            // mismatch arm still pops nothing. Same statuses, same order.
            boolean intact = settledStackIntact(f, expectedReturnInfo, expectedReturnDepth);
            if (intact) {
              f.popFrame(expectedReturnInfo);
            }
            f.leaveDirect();
            f.r[0] = raw;
            return intact ? Integer.MIN_VALUE : Abi.RETURN;
          }
          if (raw instanceof Thunk next) {
            cur = next;
            continue;
          }
          break; // decline: shared leave/r[0]/ENTER tail below (W280)
        }
        if (cur instanceof Selector sel) {
          // See Note [W43 Selector Known-Unevaluated Shorten]: raw above
          // is a fresh UNEVAL_SENTINEL read, so skip the redundant re-read.
          if (sel.tryShortenKnownUnevaluated()) {
            step--;
            continue;
          }
          break; // decline: shared leave/r[0]/ENTER tail below (W280)
        }
        // Both body-running arms live out of line in a single cold helper
        // (Pass 2 of the W42 ApplyDirect Force Budget note); the chain step
        // returns through f.r[0].
        int slow = forceDirectBodySlow(f, cur, expectedReturnInfo, expectedReturnDepth);
        if (slow == FORCE_CHAIN) {
          cur = (Thunk) f.r[0];
          continue;
        }
        return slow;
      }
      f.leaveDirect();
      f.r[0] = cur;
      return Abi.ENTER;
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
  }

  /**
   * Cold body-running arms of {@link #forceDirect} (Pass 2 of the Note below,
   * re-fused in Pass 5 for C2 register budget; see Note [W42 ApplyDirect
   * Force Budget]).
   *
   * <p>Verbatim out-of-line halves of the old hot loop, dispatched on {@code
   * cur} exactly as the inline arms were. SingleEntry half: same env
   * load/clear, fuel debit, bounded run, BLOCK propagation,
   * disturbed-stack propagation, Con fast return (popping {@code
   * expectedReturnInfo} on synchronous success), drain/fuel gating,
   * chain-or-decline tail, and direct-grant release on every exit except
   * {@link Abi#BLOCK}. Returns a terminal {@link Abi} status (or {@link
   * Integer#MIN_VALUE} on synchronous {@link Con} forcing) exactly like the
   * inline arm, or {@link #FORCE_CHAIN} with the next thunk in {@code
   * f.r[0]} for the single chain step. The SingleEntry tail keeps the Pass 4
   * fold ({@code Thunk next = (val instanceof Thunk t) ? t : null}: one
   * {@code instanceof} plus a null check).
   *
   * <p>Ordinary updating-thunk half: verbatim claim/run/publish half of the
   * old hot loop — the same claim as {@link #claimUnevaluated} (zero-CAS
   * plain store on the registered single-capability carrier, else the
   * single-word CAS) with the update frame managed inline (instead of {@link
   * #beginEvaluation}) so the body runs as a bounded leaf call; a lost claim
   * means another claimant won (park on its black hole) or a concurrent
   * publish landed (share it). Same reserve/revert discipline, {@code
   * ThunkUpdate} push/pop/publish pairing, BLOCK propagation,
   * disturbed-stack propagation, Con fast return (popping {@code
   * expectedReturnInfo} on synchronous success), and direct-grant release on
   * every exit except {@link Abi#BLOCK}. Every exit of this half is terminal
   * for the hot loop. The fused helper stays over {@code FreqInlineSize} by
   * design so C2 never inlines cold body machinery into {@link
   * #forceDirect}.
   */
  private static int forceDirectBodySlow(
      Fiber f, Thunk cur, Info expectedReturnInfo, int expectedReturnDepth) {
    if (cur instanceof SingleEntry se) {
      se.loadEnv(f);
    se.clearEnv();
    --f.fuel;
    int st = runBodyBoundedContinue(f, se.info.code, se.info.label, expectedReturnDepth);
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    if (st != Abi.RETURN
        || f.stackDepthRefs() != expectedReturnDepth
        || f.topInfo() != expectedReturnInfo) {
      f.leaveDirect();
      return st;
    }
    Object val = f.r[0];
    if (val instanceof Con) {
      if (Apply.drainGateOpen(f) && f.fuel > 1) {
        f.popFrame(expectedReturnInfo);
        f.leaveDirect();
        f.r[0] = val;
        return Integer.MIN_VALUE;
      }
      f.leaveDirect();
      return Abi.RETURN;
    }
    // W42-3e: single type test for the Thunk tail. The old shape tested
    // `val instanceof Thunk` twice (once with the drain/fuel gate, once for
    // the ENTER/RETURN verdict); the folded null test below answers both
    // with one instanceof plus a null check, saving bytecode in this
    // near-budget half. See Note [W42 ApplyDirect Force Budget] Pass 4.
    Thunk next = (val instanceof Thunk t) ? t : null;
    if (next != null && Apply.drainGateOpen(f) && f.fuel > 2) {
      f.r[0] = next;
      return FORCE_CHAIN;
    }
    f.leaveDirect();
    return (next != null) ? Abi.ENTER : Abi.RETURN;
    }
    // Fused ordinary updating-thunk half: control reaches here only for
    // non-SingleEntry thunks (the SingleEntry arm above always returns).
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      if (cur.stateOrPayload != UNEVAL_SENTINEL) {
        f.leaveDirect();
        f.r[0] = cur;
        return Abi.ENTER;
      }
      cur.stateOrPayload = f;
    } else if (!STATE_OR_PAYLOAD.compareAndSet(cur, UNEVAL_SENTINEL, f)) {
      f.leaveDirect();
      f.r[0] = cur;
      return Abi.ENTER;
    }
    // Post-G/H phase attribution: the black-hole claim was won.
    RtsCounters.bumpBlackholeClaim();
    if (!f.reserveCurrentSegment(0, 2)) {
      cur.revertBlackhole();
      f.leaveDirect();
      return f.reserveFailed();
    }
    f.pushR(cur);
    f.pushInfo(ThunkUpdate.frame());
    int updateDepth = f.stackDepthRefs();
    cur.loadEnv(f);
    --f.fuel;
    int st = runBodyBoundedContinue(f, cur.info.code, cur.info.label, updateDepth);
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    if (st != Abi.RETURN
        || f.stackDepthRefs() != updateDepth
        || f.topInfo() != ThunkUpdate.frame()) {
      f.leaveDirect();
      return st;
    }
    Object val = f.r[0];
    if (val instanceof Thunk) {
      // Keep (cur, ThunkUpdate.frame()) on the stack so the dispatcher
      // chains update frames cleanly.
      f.leaveDirect();
      return Abi.ENTER;
    }
    Object popped = f.popThunkUpdatee();
    f.dropTopSpecialIf(ThunkUpdate.frame());
    if (popped != cur) {
      f.leaveDirect();
      return f.fault("direct force popped a foreign update frame");
    }
    cur.publish(val);
    f.r[0] = val;
    if (val instanceof Con
        && f.stackDepthRefs() == expectedReturnDepth
        && f.topInfo() == expectedReturnInfo
        && Apply.drainGateOpen(f)
        && f.fuel > 1) {
      f.popFrame(expectedReturnInfo);
      f.leaveDirect();
      f.r[0] = val;
      return Integer.MIN_VALUE;
    }
    f.leaveDirect();
    return Abi.RETURN;
  }

  /*
   * Note [W42 ApplyDirect Force Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * WO-W42-HOTSPOT-PHASE2 (higher-order-pap:fusion; NoFib lazy AST
   * workloads): Apply.enterThenApply* routes every apply of a Thunk target
   * through forceForApplyDirect, which carried the settled-value fast path
   * plus both body-running arms inline (933 B, nearly 3x HotSpot C2
   * FreqInlineSize of 325 B, see HotMethodOutliner#FREQ_INLINE_SIZE). The
   * direct-force fast path that Wave 32C built to avoid the dispatcher
   * bounce could therefore never inline, and every saturated higher-order
   * call paid a call plus out-of-line execution.
   *
   * The hot loop below now handles only settled shapes inline (published
   * Pap / FUNCTION Info fast return, Thunk-chain hop, Selector and
   * settled-value declines). The two body-running arms — the SingleEntry
   * inline run and the ordinary updating-thunk claim/run/publish sequence —
   * live in the cold forceApplySingleEntrySlow / forceApplyUpdateSlow
   * helpers with byte-identical gates, order, stack/fuel/drain discipline,
   * and return codes. The SingleEntry chain step reports through the
   * private FORCE_CHAIN signal (Integer.MAX_VALUE: disjoint from every Abi
   * body status and from the MIN_VALUE direct-force success signal) with
   * the next thunk in f.r[0], so the single bounded loop — and its up-to-4
   * step budget — still lives in exactly one place.
   *
   * Preserved exactly: claim CAS (zero-CAS single-carrier lane plus the
   * single-word fallback), reserve/revert discipline, ThunkUpdate
   * push/pop/publish pairing, BLOCK grant discipline (BLOCK never releases
   * the direct grant; every other exit, including a leaking Throwable,
   * releases exactly one via the hot method's finally-equivalent catch),
   * fuel debit/YIELD, drain-gate checks, DONE-rollback shape, fault strings,
   * and the r[0]/stack postconditions of every exit (INV-STACK-001..005,
   * INV-RTS-001/002/004 intact). 100% general-purpose: no benchmark,
   * symbol, or posture special-casing (INV-QUAL-006); C2 remains free to
   * inline either helper when its shape goes hot.
   *
   * Pass 2 (Wave 42 Size follow-up): the Wave-32A case-scrutinee sibling
   * {@link Thunk#forceDirect} carried the same two body-running arms inline
   * (816 B, 2.5x FreqInlineSize) on the blackholing/claim path — the
   * remaining hot method over budget after Pass 1 (Capability, Stack, and
   * the message/TSO carriers were already under budget; the 901 B
   * enterForCaseReturnSlow was a cold-by-design slow lane until Pass 6
   * below split it the same way). Its SingleEntry
   * inline run and ordinary updating-thunk claim/run/publish sequence now
   * live in the single cold forceDirectBodySlow helper (one call site: a
   * second dispatch would cost another call plus branch in the hot loop)
   * with byte-identical gates, order, stack/fuel/drain discipline, and
   * return codes (Con fast return with expectedReturnInfo popped on
   * synchronous success instead of the apply variant's Pap/FUNCTION check).
   * The SingleEntry chain step reuses the same private FORCE_CHAIN signal
   * with the next thunk in f.r[0]. Same preserved-exactly contract as
   * Pass 1.
   *
   * <p>Pass 3 (WO-10-3A, Temurin C2 follow-up, SUPERSEDED by Pass 5):
   * split the fused helper into a dispatch trampoline plus per-arm halves
   * under {@code FreqInlineSize} so C2 could inline the SingleEntry half at
   * hot sites. The 6-SHA warm bisect (darwin-4) proved this wrong: the split
   * let C2 inline the SingleEntry (and/or updating) cold body arm directly
   * into {@code forceDirect}, blowing its inline/register budget on hot
   * updating-thunk loops (bytestring-builder-binary +22.6%,
   * stm-contended-bank +56.9%, Temurin +1.85% overall). Pass 3 is retained
   * here only as history; do not re-split.
   *
   * <p>Pass 4 (WO-11-3A, w42-3e): fold the doubled {@code val instanceof
   * Thunk} tail test in the SingleEntry paths (the {@code forceDirectBodySlow}
   * SingleEntry branch and {@code forceApplySingleEntrySlow}) into one
   * {@code instanceof} plus a null check. The old shape tested the type once
   * with the drain/fuel gate and again for the ENTER/RETURN verdict; the
   * folded {@code Thunk next = (val instanceof Thunk t) ? t : null} answers
   * both, saving one {@code instanceof} + branch of bytecode in each
   * near-budget path (javap -c: two {@code instanceof #Thunk} down to one).
   * Truth table, gate order, grant release, and {@code FORCE_CHAIN} chaining
   * are unchanged; the fold triggers on closure shape only, never on a
   * benchmark, symbol, or posture name (INV-QUAL-006).
   *
   * <p>Pass 5 (W42 regression repair): re-fuse the cold body arms into the
   * single {@code forceDirectBodySlow} helper (Pass 2 shape, Pass 4 fold
   * kept). The fused helper stays over {@code FreqInlineSize} by design so
   * C2 never pulls cold updating-thunk machinery into {@code forceDirect};
   * {@code forceDirect} itself stays compact (W280: comfortably under FreqInlineSize) and never inlines body
   * arms into updating-thunk callers. Hot loop, gates, order, return codes,
   * and the {@code FORCE_CHAIN} protocol are unchanged; 100% general-purpose,
   * no benchmark, symbol, or posture special-casing (INV-QUAL-006),
   * INV-STACK-001..005 intact (the chain value still travels in {@code
   * f.r[0]}, never in a new Java local across a safe point).
   *
   * <p>Pass 6 (W44 thunk-case-return-hotpath-opt): the Wave-33A
   * case-scrutinee sibling {@code enterForCaseReturnSlow} carried the same
   * two body-running arms inline (901 B, 2.8x FreqInlineSize) — the last
   * hot method over budget. Its SingleEntry inline run and ordinary
   * updating-thunk claim/run/publish sequence now live in the single cold
   * {@code enterForCaseReturnBodySlow} helper (one call site) with
   * byte-identical gates, order, stack/fuel/drain discipline, and return
   * codes (Con/Pap fast return with the caller's return frame left on top
   * for transfer instead of the apply variant's MIN_VALUE signal). The
   * SingleEntry chain step reuses the same private {@code FORCE_CHAIN}
   * signal with the next thunk in {@code f.r[0]}; the grant stays held
   * across the chain step exactly like the old inline {@code continue}.
   * Same preserved-exactly contract as Pass 2/5 (claim CAS, zero-CAS
   * single-carrier lane, reserve/revert discipline, ThunkUpdate
   * push/pop/publish pairing, BLOCK grant discipline, fuel debit/YIELD,
   * drain-gate checks, DONE-rollback shape, fault strings, and the
   * r[0]/stack postconditions of every exit; INV-STACK-001..005,
   * INV-RTS-001/002/004 intact). 100% general-purpose: no benchmark,
   * symbol, or posture special-casing (INV-QUAL-006).
   */
  /**
   * Wave 32C: bounded direct forcing of an apply target to a {@link Pap} or
   * {@code FUNCTION} {@link Info}, called from {@code Apply.enterThenApply*}
   * after the caller has reserved and pushed its exact {@code ApplyFrame}(s)
   * ({@code expectedDepthRefs == f.stackDepthRefs()} on entry, with {@code
   * expectedTopFrame} on top).
   *
   * <p>Mirrors {@link #forceDirect} step for step (same gates, same up-to-4
   * bounded leaf steps, same {@code ThunkUpdate} push/pop/publish discipline
   * for updating thunks, same {@code SingleEntry} inline run, same {@link
   * Abi#BLOCK} grant discipline) except the synchronous target is a function
   * value ({@link Pap} or {@code FUNCTION} {@link Info}) instead of a {@link
   * Con}.
   *
   * <p>Return convention: {@link Integer#MIN_VALUE} iff {@code root}
   * evaluated synchronously to a {@link Pap} or {@code FUNCTION} {@link
   * Info}, the explicit stack is untouched ({@code expectedTopFrame} still
   * on top at {@code expectedDepthRefs}), the drain gate is open with fuel
   * left, and this method has already released the direct grant and placed
   * the resolved function value in {@code f.r[0]} — leaving {@code
   * expectedTopFrame} on top for the {@code Apply} caller to pop cleanly
   * before saturating/entering inline (returning {@link Abi#RETURN} or
   * {@link Abi#RAISE} directly without bouncing). Every other outcome is a
   * standard {@link Abi} status for the dispatcher loop with the explicit
   * stack left 100% valid.
   *
   * <p>On {@link Abi#BLOCK} the grant is deliberately <em>not</em> released:
   * {@link Fiber#park} already reset the direct depth and post-park touching
   * of the fiber is prohibited. Every other exit path (including a leaking
   * {@link Throwable}, which is fatal) releases exactly one grant.
   */
  public static int forceForApplyDirect(Fiber f, Thunk root, Info expectedTopFrame,
      int expectedDepthRefs) {
    if (directForceGateClosed(f) || !f.tryEnterThunkDirect()) {
      return Abi.ENTER;
    }
    try {
      Thunk cur = root;
      for (int step = 0; step < 4; step++) {
        Object raw = slotAcquireOf(cur);
        if (raw != UNEVAL_SENTINEL) {
          if (raw instanceof Pap
              || (raw instanceof Info info && info.kind == Abi.FUNCTION)) {
            if (settledStackIntact(f, expectedTopFrame, expectedDepthRefs)) {
              f.leaveDirect();
              f.r[0] = raw;
              return Integer.MIN_VALUE;
            }
            // Disturbed stack: decline so the caller never pops a frame it
            // did not push; the dispatcher enters the thunk normally.
            break; // shared leave/r[0]/ENTER tail below (W280)
          }
          if (raw instanceof Thunk next) {
            cur = next;
            continue;
          }
          break; // decline: shared leave/r[0]/ENTER tail below (W280)
        }
        if (cur instanceof Selector) {
          break; // decline: shared leave/r[0]/ENTER tail below (W280)
        }
        if (cur instanceof SingleEntry se) {
          // Body-running arm lives out of line (see Note [W42 ApplyDirect
          // Force Budget]); the chain step returns through f.r[0].
          int slow = forceApplySingleEntrySlow(f, se, expectedTopFrame, expectedDepthRefs);
          if (slow == FORCE_CHAIN) {
            cur = (Thunk) f.r[0];
            continue;
          }
          return slow;
        }
        // Ordinary updating-thunk arm lives out of line (same Note); every
        // exit is terminal, so the loop never falls through here.
        return forceApplyUpdateSlow(f, cur, root, expectedTopFrame, expectedDepthRefs);
      }
      f.leaveDirect();
      f.r[0] = cur;
      return Abi.ENTER;
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
  }

  /**
   * Chain signal for {@link #forceApplySingleEntrySlow}: the SingleEntry
   * body produced another {@link Thunk} (in {@code f.r[0]}) and the hot
   * {@link #forceForApplyDirect} loop must advance to it within its step
   * budget. Disjoint from every {@link Abi} body status and from the
   * {@link Integer#MIN_VALUE} direct-force success signal; only the helper
   * manufactures it and only the hot loop consumes it. See Note [W42
   * ApplyDirect Force Budget].
   */
  private static final int FORCE_CHAIN = Integer.MAX_VALUE;

  /**
   * Cold SingleEntry arm of {@link #forceForApplyDirect} (see Note [W42
   * ApplyDirect Force Budget]). Verbatim body-running half of the old hot
   * loop: same env load/clear, fuel debit, bounded run, BLOCK propagation,
   * disturbed-stack handling (including the synthetic-DONE decline),
   * Pap/FUNCTION fast return, drain/fuel gating, chain-or-decline tail, and
   * direct-grant release on every exit except {@link Abi#BLOCK}. Returns a
   * terminal {@link Abi} status (or {@link Integer#MIN_VALUE} on synchronous
   * function forcing) exactly like the inline arm, or {@link #FORCE_CHAIN}
   * with the next thunk in {@code f.r[0]} for the single chain step.
   */
  private static int forceApplySingleEntrySlow(
      Fiber f, SingleEntry se, Info expectedTopFrame, int expectedDepthRefs) {
    Thunk cur = se;
    se.loadEnv(f);
    se.clearEnv();
    --f.fuel;
    int st = runBodyBoundedContinue(f, se.info.code, se.info.label, expectedDepthRefs);
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    if (st != Abi.RETURN
        || f.stackDepthRefs() != expectedDepthRefs
        || f.topInfo() != expectedTopFrame) {
      f.leaveDirect();
      if (st != Abi.DONE) {
        // A real compiled body owns every non-RETURN status (CONTINUE
        // tail transfer via f.next, RAISE via f.raised, YIELD, FAULT,
        // EXIT_REQUEST, or a disturbed-stack ENTER/RETURN): propagate
        // it directly. The single-entry env was already cleared, so
        // re-entering cur would run the body on nulled free variables.
        return st;
      }
      // Synthetic DONE (a test stub, never a real compiled body):
      // decline to the Wave32B bounce with the thunk in r[0].
      f.r[0] = cur;
      return Abi.ENTER;
    }
    Object val = f.r[0];
    if (val instanceof Pap
        || (val instanceof Info info && info.kind == Abi.FUNCTION)) {
      if (Apply.drainGateOpen(f) && f.fuel > 1) {
        f.leaveDirect();
        f.r[0] = val;
        return Integer.MIN_VALUE;
      }
      // Drain/fuel gate closed after SingleEntry env was cleared:
      // never re-enter cleared cur; return val via RETURN to expectedTopFrame.
      f.leaveDirect();
      f.r[0] = val;
      return Abi.RETURN;
    }
    // W42-3e: single type test for the Thunk tail (same fold as the
    // forceDirect half above; one instanceof plus a null check).
    Thunk next = (val instanceof Thunk t) ? t : null;
    if (next != null && Apply.drainGateOpen(f) && f.fuel > 2) {
      f.r[0] = next;
      return FORCE_CHAIN;
    }
    f.leaveDirect();
    if (next != null) {
      return Abi.ENTER;
    }
    // Data in function position: the SingleEntry env was already
    // cleared and val is already in r[0] with expectedTopFrame on top,
    // so return it exactly like forceDirect (never re-enter the
    // cleared cur).
    return Abi.RETURN;
  }

  /**
   * Cold ordinary updating-thunk arm of {@link #forceForApplyDirect}.
   * See Note [W42 ApplyDirect Force Budget]: verbatim claim/run/publish half
   * of the old hot loop: same zero-CAS/single-word claim, reserve/revert
   * discipline, {@code ThunkUpdate} push/pop/publish pairing, BLOCK
   * propagation, disturbed-stack handling (including the synthetic-DONE
   * rollback to {@code root}), Thunk-chain decline, publish-then-force
   * tail, and direct-grant release on every exit except {@link Abi#BLOCK}.
   * Every exit is terminal for the hot loop.
   */
  private static int forceApplyUpdateSlow(
      Fiber f, Thunk cur, Thunk root, Info expectedTopFrame, int expectedDepthRefs) {
    // Ordinary updating thunk: same claim as {@link #forceDirect}
    // (zero-CAS on the registered single-capability carrier, else the
    // single-word CAS) with the update frame managed inline.
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      if (cur.stateOrPayload != UNEVAL_SENTINEL) {
        f.leaveDirect();
        f.r[0] = cur;
        return Abi.ENTER;
      }
      cur.stateOrPayload = f;
    } else if (!STATE_OR_PAYLOAD.compareAndSet(cur, UNEVAL_SENTINEL, f)) {
      f.leaveDirect();
      f.r[0] = cur;
      return Abi.ENTER;
    }
    // Post-G/H phase attribution: the black-hole claim was won.
    RtsCounters.bumpBlackholeClaim();
    if (!f.reserveCurrentSegment(0, 2)) {
      cur.revertBlackhole();
      f.leaveDirect();
      return f.reserveFailed();
    }
    f.pushR(cur);
    f.pushInfo(ThunkUpdate.frame());
    int updateDepth = f.stackDepthRefs();
    cur.loadEnv(f);
    --f.fuel;
    int st = runBodyBoundedContinue(f, cur.info.code, cur.info.label, updateDepth);
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    if (st != Abi.RETURN
        || f.stackDepthRefs() != updateDepth
        || f.topInfo() != ThunkUpdate.frame()) {
      f.leaveDirect();
      if (st != Abi.DONE) {
        // A real compiled body owns every non-RETURN status (CONTINUE
        // tail transfer via f.next, RAISE via f.raised, YIELD, FAULT,
        // EXIT_REQUEST, or a disturbed-stack ENTER/RETURN): propagate
        // it directly with the update frame still on the stack so the
        // dispatcher unwinds/publishes exactly like the Wave32B shape.
        // Rolling back here would pop ThunkUpdate, revert the blackhole,
        // and re-enter the body (infinite loop on raise#, double run on
        // tail transfer).
        return st;
      }
      // Synthetic DONE (a test stub, never a real compiled body): roll
      // the claim back when the body left the stack clean so the
      // dispatcher re-enters exactly the Wave32B shape; otherwise the
      // body owns the stack and its status stands.
      if (f.stackDepthRefs() == updateDepth && f.topInfo() == ThunkUpdate.frame()) {
        Object popped = f.popThunkUpdatee();
        f.dropTopSpecialIf(ThunkUpdate.frame());
        if (popped != cur) {
          return f.fault("direct force popped a foreign update frame");
        }
        cur.revertBlackhole();
        f.r[0] = root;
        return Abi.ENTER;
      }
      return st;
    }
    Object val = f.r[0];
    if (val instanceof Thunk) {
      // Keep (cur, ThunkUpdate.frame()) on the stack so the dispatcher
      // chains update frames cleanly.
      f.leaveDirect();
      return Abi.ENTER;
    }
    Object popped = f.popThunkUpdatee();
    f.dropTopSpecialIf(ThunkUpdate.frame());
    if (popped != cur) {
      f.leaveDirect();
      return f.fault("direct force popped a foreign update frame");
    }
    cur.publish(val);
    f.r[0] = val;
    if ((val instanceof Pap
        || (val instanceof Info info && info.kind == Abi.FUNCTION))
        && f.stackDepthRefs() == expectedDepthRefs
        && f.topInfo() == expectedTopFrame
        && Apply.drainGateOpen(f)
        && f.fuel > 1) {
      f.leaveDirect();
      f.r[0] = val;
      return Integer.MIN_VALUE;
    }
    // Published non-Pap (data in function position): decline with the
    // thunk in r[0] so the dispatcher bounces exactly like Wave32B.
    f.leaveDirect();
    f.r[0] = cur;
    return Abi.ENTER;
  }

  /**
   * Wave 33A: bounded direct evaluation of a case scrutinee, called from the
   * {@code CaseE} slow path ({@code enterThenCase}) after the caller has
   * pushed its {@code enterReturnBlock} continuation frame (that frame is on
   * top of the explicit stack on entry).
   *
   * <p>Unlike {@link #forceDirect} (which pops {@code expectedReturnInfo} on
   * synchronous completion for an inline {@code go}), this method has no
   * inline continuation: the single continuation lives in
   * {@code b<returnLabel>} on top of the explicit stack. Every synchronous
   * success therefore leaves the evaluated WHNF value in {@code f.r[0]} with
   * the caller's return frame still on top and returns {@link Abi#RETURN},
   * so the caller transfers directly (or the dispatcher resumes through
   * the return block). Every other outcome is a standard {@link Abi} status
   * with the explicit stack 100% valid.
   *
   * <p>Fast check 1 needs no forcing: an already-WHNF {@link Con} or {@link
   * Pap} (a {@code Pap} is WHNF for polymorphic {@code seq}/{@code poly}
   * cases; see {@code Dispatcher} {@code ENTER} handling) returns {@link
   * Abi#RETURN} with the unwrapped value in {@code f.r[0]}. Fast check 2
   * mirrors {@link #forceForApplyDirect} step for step (same gates, same
   * up-to-4 bounded leaf steps, same {@code ThunkUpdate} push/pop/publish
   * discipline for updating thunks, same {@code SingleEntry} inline run,
   * same {@link Abi#BLOCK} grant discipline, same Pitfall-B propagation of
   * all real non-{@code DONE} statuses) except the synchronous target is a
   * case scrutinee ({@link Con} or {@link Pap}) instead of a function
   * value. Kill-switched by {@code -Dghcjvm.rts.directThunkForce} like
   * {@link #forceDirect}/{@link #forceForApplyDirect}.
   *
   * <p>On {@link Abi#BLOCK} the grant is deliberately <em>not</em> released:
   * {@link Fiber#park} already reset the direct depth and post-park touching
   * of the fiber is prohibited. Every other exit path (including a leaking
   * {@link Throwable}, which is fatal) releases exactly one grant.
   */
  public static int enterForCaseReturn(Fiber f, Object target) {
    Object u = unwrapIfCon(target);
    if (u instanceof Con || u instanceof Pap) {
      if (!directThunkForceEnabled()) {
        f.r[0] = target;
        return Abi.ENTER;
      }
      f.r[0] = u;
      return Abi.RETURN;
    }
    return enterForCaseReturnSlow(f, target);
  }

  private static int enterForCaseReturnSlow(Fiber f, Object target) {
    if (directForceGateClosed(f)
        || !(target instanceof Thunk root)
        || !f.tryEnterThunkDirect()) {
      f.r[0] = target;
      return Abi.ENTER;
    }
    try {
      int entryDepth = f.stackDepthRefs();
      Info entryTop = f.topInfo();
      Thunk cur = root;
      for (int step = 0; step < 4; step++) {
        Object raw = slotAcquireOf(cur);
        if (raw != UNEVAL_SENTINEL) {
          if (raw instanceof Con || raw instanceof Pap) {
            if (settledStackIntact(f, entryTop, entryDepth)) {
              f.leaveDirect();
              f.r[0] = raw;
              return Abi.RETURN;
            }
            break; // decline: shared leave/r[0]/ENTER tail below (W280)
          }
          if (raw instanceof Thunk next) {
            cur = next;
            continue;
          }
          break; // decline: shared leave/r[0]/ENTER tail below (W280)
        }
        if (cur instanceof Selector sel) {
          // See Note [W43 Selector Known-Unevaluated Shorten]: raw above
          // is a fresh UNEVAL_SENTINEL read, so skip the redundant re-read.
          if (sel.tryShortenKnownUnevaluated()) {
            step--;
            continue;
          }
          break; // decline: shared leave/r[0]/ENTER tail below (W280)
        }
        // Both body-running arms live out of line in the single cold
        // enterForCaseReturnBodySlow helper (Pass 6 of the W42 Note); the
        // SingleEntry chain step returns through f.r[0].
        int slow = enterForCaseReturnBodySlow(f, cur, root, entryDepth, entryTop);
        if (slow == FORCE_CHAIN) {
          cur = (Thunk) f.r[0];
          continue;
        }
        return slow;
      }
      f.leaveDirect();
      f.r[0] = cur;
      return Abi.ENTER;
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
  }

  /**
   * Cold body-running arms of {@link #enterForCaseReturnSlow} (Pass 6 of
   * the Note below, same Pass 2/5 shape as {@link #forceDirectBodySlow}).
   *
   * <p>Verbatim out-of-line halves of the old hot loop, dispatched on
   * {@code cur} exactly as the inline arms were. SingleEntry half: same
   * env load/clear, fuel debit, bounded run, BLOCK propagation,
   * disturbed-stack propagation, Con/Pap fast return, drain/fuel gating,
   * chain-or-decline tail, and direct-grant release on every exit except
   * {@link Abi#BLOCK}. Returns a terminal {@link Abi} status on
   * synchronous completion exactly like the inline arm, or {@link
   * #FORCE_CHAIN} with the next thunk in {@code f.r[0]} for the single
   * chain step (the direct grant stays held across the chain step,
   * exactly like the old inline `continue`).
   *
   * <p>Ordinary updating-thunk half: verbatim claim/run/publish half of
   * the old hot loop — the same claim as {@link #claimUnevaluated}
   * (zero-CAS plain store on the registered single-capability carrier,
   * else the single-word CAS) with the update frame managed inline
   * (instead of {@link #beginEvaluation}) so the body runs as a bounded
   * leaf call; a lost claim means another claimant won (park on its black
   * hole) or a concurrent publish landed (share it). Same
   * reserve/revert discipline, {@code ThunkUpdate} push/pop/publish
   * pairing, BLOCK propagation, disturbed-stack propagation (including
   * the synthetic-DONE rollback to {@code root}), Con/Pap fast return,
   * and direct-grant release on every exit except {@link Abi#BLOCK}.
   * Every exit of this half is terminal for the hot loop. The fused
   * helper stays over {@code FreqInlineSize} by design so C2 never pulls
   * cold updating-thunk machinery into {@link #enterForCaseReturnSlow};
   * See Note [W42 ApplyDirect Force Budget] Pass 5.
   */
  private static int enterForCaseReturnBodySlow(
      Fiber f, Thunk cur, Thunk root, int entryDepth, Info entryTop) {
    if (cur instanceof SingleEntry se) {
      se.loadEnv(f);
      se.clearEnv();
      --f.fuel;
      int st = runBodyBoundedContinue(f, se.info.code, se.info.label, entryDepth);
      if (st == Abi.BLOCK) {
        return Abi.BLOCK;
      }
      if (st != Abi.RETURN
          || f.stackDepthRefs() != entryDepth
          || f.topInfo() != entryTop) {
        f.leaveDirect();
        if (st != Abi.DONE) {
          // A real compiled body owns every non-RETURN status (CONTINUE
          // tail transfer via f.next, RAISE via f.raised, YIELD, FAULT,
          // EXIT_REQUEST, or a disturbed-stack ENTER/RETURN): propagate
          // it directly. The single-entry env was already cleared, so
          // re-entering cur would run the body on nulled free variables.
          return st;
        }
        // Synthetic DONE (a test stub, never a real compiled body):
        // decline with the thunk in r[0].
        f.r[0] = cur;
        return Abi.ENTER;
      }
      Object val = f.r[0];
      if (val instanceof Con || val instanceof Pap) {
        // SingleEntry env was already cleared and val is in r[0] with the
        // caller's return frame intact; caller's tryDirectReturn gates
        // fuel/inbox before resuming inline vs bouncing RETURN.
        f.leaveDirect();
        f.r[0] = val;
        return Abi.RETURN;
      }
      if (val instanceof Thunk next && Apply.drainGateOpen(f) && f.fuel > 2) {
        f.r[0] = next;
        return FORCE_CHAIN;
      }
      f.leaveDirect();
      if (val instanceof Thunk) {
        return Abi.ENTER;
      }
      // Data in case position: the SingleEntry env was already cleared
      // and val is already in r[0] with the return frame on top, so
      // return it exactly like forceForApplyDirect (never re-enter the
      // cleared cur).
      return Abi.RETURN;
    }
    // Fused ordinary updating-thunk half: control reaches here only for
    // non-SingleEntry thunks (the SingleEntry arm above always returns).
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      if (cur.stateOrPayload != UNEVAL_SENTINEL) {
        f.leaveDirect();
        f.r[0] = cur;
        return Abi.ENTER;
      }
      cur.stateOrPayload = f;
    } else if (!STATE_OR_PAYLOAD.compareAndSet(cur, UNEVAL_SENTINEL, f)) {
      f.leaveDirect();
      f.r[0] = cur;
      return Abi.ENTER;
    }
    // Post-G/H phase attribution: the black-hole claim was won.
    RtsCounters.bumpBlackholeClaim();
    if (!f.reserveCurrentSegment(0, 2)) {
      cur.revertBlackhole();
      f.leaveDirect();
      return f.reserveFailed();
    }
    f.pushR(cur);
    f.pushInfo(ThunkUpdate.frame());
    int updateDepth = f.stackDepthRefs();
    cur.loadEnv(f);
    --f.fuel;
    int st = runBodyBoundedContinue(f, cur.info.code, cur.info.label, updateDepth);
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    if (st != Abi.RETURN
        || f.stackDepthRefs() != updateDepth
        || f.topInfo() != ThunkUpdate.frame()) {
      f.leaveDirect();
      if (st != Abi.DONE) {
        // A real compiled body owns every non-RETURN status (CONTINUE
        // tail transfer via f.next, RAISE via f.raised, YIELD, FAULT,
        // EXIT_REQUEST, or a disturbed-stack ENTER/RETURN): propagate
        // it directly with the update frame still on the stack so the
        // dispatcher unwinds/publishes exactly like the Wave32B shape.
        // Rolling back here would pop ThunkUpdate, revert the blackhole,
        // and re-enter the body (infinite loop on raise#, double run on
        // tail transfer).
        return st;
      }
      // Synthetic DONE (a test stub, never a real compiled body): roll
      // the claim back when the body left the stack clean so the
      // dispatcher re-enters exactly the Wave32B shape; otherwise the
      // body owns the stack and its status stands.
      if (f.stackDepthRefs() == updateDepth && f.topInfo() == ThunkUpdate.frame()) {
        Object popped = f.popThunkUpdatee();
        f.dropTopSpecialIf(ThunkUpdate.frame());
        if (popped != cur) {
          return f.fault("direct force popped a foreign update frame");
        }
        cur.revertBlackhole();
        f.r[0] = root;
        return Abi.ENTER;
      }
      return st;
    }
    Object val = f.r[0];
    if (val instanceof Thunk) {
      // Keep (cur, ThunkUpdate.frame()) on the stack so the dispatcher
      // chains update frames cleanly.
      f.leaveDirect();
      return Abi.ENTER;
    }
    Object popped = f.popThunkUpdatee();
    f.dropTopSpecialIf(ThunkUpdate.frame());
    if (popped != cur) {
      f.leaveDirect();
      return f.fault("direct force popped a foreign update frame");
    }
    cur.publish(val);
    f.r[0] = val;
    if ((val instanceof Con || val instanceof Pap)
        && f.stackDepthRefs() == entryDepth
        && f.topInfo() == entryTop
        && Apply.drainGateOpen(f)
        && f.fuel > 1) {
      f.leaveDirect();
      f.r[0] = val;
      return Abi.RETURN;
    }
    // Published non-case value: decline with the thunk in r[0] so the
    // dispatcher bounces exactly like the unforced shape.
    f.leaveDirect();
    f.r[0] = cur;
    return Abi.ENTER;
  }

  /**
   * Synchronous unwind of an UPDATE frame (Goal 0007) and BH-1 owner-death
   * revert. CAS the black hole back to {@link #UNEVALUATED} and wake
   * waiters so they retry enter. A lost CAS means already published.
   *
   * <p>D-180: when the slot is a re-claimed {@link ApStack} suspension (the
   * claim displaced the published suspension into the installing
   * {@link ContendedBlackhole}), the revert restores {@link #INDIRECTION}
   * over the intact suspension instead of {@link #UNEVALUATED}: the next
   * enter resumes the {@link ApStack} rather than re-running the body with
   * a wiped environment. Waiters wake on both paths.
   *
   * <p>R3-6 is structural now: the owner lives in the slot reference
   * itself, so there is no separate owner write that could land after the
   * revert CAS and erase a new claimer's owner. The witness CAS only
   * succeeds while the slot still holds the observed black hole.
   * See Note [Thunk Single-Word Claim-Publish-Revert].
   */
  public void revertBlackhole() {
    revertBlackholeImpl(false, null);
  }

  /**
   * W189-05: witnessed owner-death revert for duplicate-work time travel
   * (INV-RTS-002/004). Reverts only while the current black hole is still
   * owned by {@code owner} (reference identity); a different worker's live
   * duplicate claim is left untouched (fail closed) instead of yanked.
   * Non-blackhole slots never revert, whatever the witness.
   *
   * @return true when the witness held and the revert CAS won.
   */
  boolean revertBlackholeIfOwner(Fiber owner) {
    return revertBlackholeImpl(true, owner);
  }

  /**
   * Shared revert core (See Note [Thunk Single-Word Claim-Publish-Revert]):
   * owner-witness check, displaced-suspension restore, witness CAS, and
   * exactly-once waiter wake, all under {@link RtsLock#LOCK}. The single
   * acquire plus the witness CAS keep R3-6 structural: no owner write can
   * land after the revert CAS and erase a new claimer's owner.
   */
  private boolean revertBlackholeImpl(boolean witnessed, Fiber owner) {
    synchronized (RtsLock.LOCK) {
      Object cur = STATE_OR_PAYLOAD.getAcquire(this);
      ContendedBlackhole cb =
          cur instanceof ContendedBlackhole c ? c : null;
      if (cb == null && !(cur instanceof Fiber)) {
        return false;
      }
      if (witnessed) {
        Fiber currentOwner = cb != null ? cb.owner : (Fiber) cur;
        if (currentOwner != owner) {
          return false;
        }
      }
      Object restore = UNEVAL_SENTINEL;
      if (cb != null && cb.displaced instanceof ApStack ap) {
        // D-180: the claim ran over a published suspension. Restore
        // INDIRECTION over the intact suspension so the next enter resumes
        // it, and wake any parked waiters exactly like the UNEVALUATED
        // path. D-180 P1: when the resumed computation already entered
        // the suspension (ApStack.Enter set entered=true) before the
        // synchronous RAISE unwind, the same instance cannot be re-entered
        // (single-entry invariant). Publish a fresh ApStack over the same
        // immutable frames so the next enter runs to completion; the old
        // instance stays entered forever. Only the BLACKHOLE owner reverts,
        // so no other thread writes the slot while state == BLACKHOLE.
        restore = ap.isEntered() ? new ApStack(ap.frames()) : ap;
      }
      if (!STATE_OR_PAYLOAD.compareAndSet(this, cur, restore)) {
        return false;
      }
      if (cb != null && cb.waiters != null && !cb.waiters.isEmpty()) {
        List<Waiter> ws = new ArrayList<>(cb.waiters);
        cb.waiters.clear();
        for (Waiter w : ws) {
          postWake(w);
        }
      }
      return true;
    }
  }

  /**
   * Wake every parked waiter exactly once. The caller must hold
   * {@link RtsLock#LOCK} with the drained list: parking re-checks the state
   * under the lock both before and after linking, so a concurrent link
   * missed by the drain still observes the published state itself
   * (INV-RTS-004).
   * See Note [Thunk Single-Word Claim-Publish-Revert].
   */
    void postWake(Waiter w) {
    if (!Thread.holdsLock(RtsLock.LOCK)) {
      throw new IllegalStateException("postWake requires RtsLock");
    }
    Fiber fiber = w.fiber;
    if (fiber.scheduler != null) {
      fiber.scheduler.postToOwner(fiber, new MessageBlackHoleWake(fiber, w.edge));
    } else {
      fiber.blockedOn = null;
      fiber.waitToken = null;
      if (fiber.state == FiberState.BLOCKED) {
        fiber.state = FiberState.READY;
      }
    }
  }

  private int beginEvaluation(Fiber f) {
    // Post-G/H phase attribution: the black-hole claim was won (the caller
    // verified the slot held UNEVALUATED before committing to this path).
    RtsCounters.bumpBlackholeClaim();
    if (!f.reserve(0, 2)) {
      // D-013: the claim (CAS won in enter, owner recorded) is live but no
      // update frame was pushed, so no unwind will sweep it. Revert to
      // UNEVALUATED (waiters woken) before raising, or the thunk stays
      // BLACKHOLE-owned forever.
      revertBlackhole();
      return f.reserveFailed();
    }
    f.pushR(this);
    f.pushInfo(ThunkUpdate.frame());
    CausalJfrTelemetry.onPostClaimPush(f, this);
    loadEnv(f);
    f.next = info;
    return Abi.CONTINUE;
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold self-blackhole arm of
   * {@link #parkWaiter}, out of line. Verbatim: the {@code <<loop>>} raise.
   * Caller holds {@link RtsLock#LOCK}.
   */
  private int parkWaiterSelfLoopSlow(Fiber f) {
    return f.raise(new HsException(HsException.USER, RtsExceptions.nonTermination()));
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold post-park resolution arm
   * of {@link #parkWaiter}, out of line. Verbatim: the re-read after {@link
   * Fiber#park} (unlink and share the published value, retry on revert, or
   * resume {@code RUNNING} when the black hole is still held). Caller holds
   * {@link RtsLock#LOCK}.
   */
  private int parkWaiterResolvedSlow(Fiber f, WaitEdge edge, Object again) {
    unlink(f, edge);
    f.blockedOn = null;
    f.waitToken = null;
    f.state = FiberState.RUNNING;
    if (again == UNEVAL_SENTINEL) {
      f.r[0] = this;
      return Abi.ENTER;
    }
    // R3F-4: acquire; see enter.
    return enterIndirectee(f, again);
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold lost-install race arm of
   * {@link #parkWaiter}, out of line. Verbatim: the W20-3 re-read and
   * re-resolve (share the published value, retry on revert, never park on
   * the displaced owner). Caller holds {@link RtsLock#LOCK}.
   */
  private int parkWaiterRacedSlow(Fiber f) {
    // W20-3: a lock-free publish won between the state read and the
    // install. Share the published value (or retry on a concurrent
    // revert); never park on the displaced owner.
    Object raced = STATE_OR_PAYLOAD.getAcquire(this);
    if (raced == UNEVAL_SENTINEL) {
      f.r[0] = this;
      return Abi.ENTER;
    }
    if (raced instanceof Fiber || raced instanceof ContendedBlackhole) {
      f.r[0] = this;
      return Abi.ENTER;
    }
    return enterIndirectee(f, raced);
  }

  /**
   * Park {@code f} on this black hole via {@link Fiber#park}. Installs
   * {@link ReEnter} before park (RC-2). Entering your own black hole
   * raises {@code <<loop>>} instead of parking (LOW-1, BH-4).
   */
    int parkWaiter(Fiber f) {
    synchronized (RtsLock.LOCK) {
      Object cur = STATE_OR_PAYLOAD.getAcquire(this);
      if (cur != UNEVAL_SENTINEL
          && !(cur instanceof Fiber)
          && !(cur instanceof ContendedBlackhole)) {
        // A publish landed before the park section: share the value.
        return enterIndirectee(f, cur);
      }
      if (cur == UNEVAL_SENTINEL) {
        // An owner-death revert won the race: retry the claim.
        f.r[0] = this;
        return Abi.ENTER;
      }
      Fiber o =
          cur instanceof Fiber f2 ? f2 : ((ContendedBlackhole) cur).owner;
      if (o == f) {
        return parkWaiterSelfLoopSlow(f);
      }
      WaitEdge edge = new WaitEdge(WaitEdge.Kind.BLACK_HOLE,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, this, f, NEXT_EDGE.getAndIncrement());
      f.next = ReEnter.frame();
      f.r[0] = this;
      ContendedBlackhole cb =
          cur instanceof ContendedBlackhole c ? c : installContended((Fiber) cur);
      if (cb == null) {
        return parkWaiterRacedSlow(f);
      }
      cb.linking = new Waiter(f, edge);
      try {
        Fiber.park(f, this, edge);
      } finally {
        cb.linking = null;
      }
      Object again = STATE_OR_PAYLOAD.getAcquire(this);
      if (!(again instanceof Fiber) && !(again instanceof ContendedBlackhole)) {
        return parkWaiterResolvedSlow(f, edge, again);
      }
    }
    if (f.scheduler != null) {
      f.scheduler.block(f);
    }
    return Abi.BLOCK;
  }

  /**
   * Convert an uncontended black hole to a contended one, preserving the
   * owner. Caller must hold {@link RtsLock#LOCK}; lock-free readers decode
   * both the fiber and the installed carrier as BLACKHOLE, so the swap is
   * invisible to them.
   *
   * <p>W20-3: a CAS, never a blind store — a lock-free {@link #publish} fast
   * CAS may win between the caller's state read and this install. A lost
   * CAS returns null and the caller re-resolves (shares the published value
   * or retries on revert) instead of overwriting the published value with
   * the black hole (ADR 0013 L1/L3).
   * See Note [Thunk Single-Word Claim-Publish-Revert].
   */
  private ContendedBlackhole installContended(Fiber owner) {
    ContendedBlackhole cb = new ContendedBlackhole();
    cb.owner = owner;
    if (!STATE_OR_PAYLOAD.compareAndSet(this, owner, cb)) {
      return null;
    }
    return cb;
  }

  void dropWaiterForAsync(Fiber f) {
    synchronized (RtsLock.LOCK) {
      unlink(f, f.waitToken);
    }
  }

  // Package-private (W289): the nested ThunkW1/PrimResult snapshot-enter
  // arms dispatch here directly (See Note [W289 Fused Scalar
  // Publish-Enter and Settled-Con Peek]); same-package only, no new API.
  int enterIndirectee(Fiber f, Object raw) {
    // Wave 41B: a concurrent updateW1 may have published the W1_EVALUATED
    // marker between a ThunkW1.enter read and this re-read. Box through the
    // owning thunk instead of leaking the marker.
    // See Note [ThunkW1 Unboxed Scalar Result and JMM Ordering].
    if (raw == ThunkW1.W1_EVALUATED && this instanceof ThunkW1 w1) {
      f.r[0] = w1.boxedW1();
      return Abi.RETURN;
    }
    // Wave 41-02: a concurrent updatePrim may have published SETTLED_PRIM
    // between a PrimResult.enter read and this re-read. Box on demand
    // through the owning thunk instead of leaking the marker.
    // See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering].
    if (raw == PrimResult.SETTLED_PRIM && this instanceof PrimResult pr) {
      f.r[0] = pr.boxSettled();
      return Abi.RETURN;
    }
    Object p = unboxPayload(raw);
    if (p instanceof RaiseClosure rc) {
      return f.raise(rc.exception());
    }
    if (p instanceof ApStack ap) {
      // See Note [B3 Thunk Entry Indirection Collapse].
      return enterSuspendedApStack(f, raw, ap);
    }
    f.r[0] = p;
    return Abi.RETURN;
  }

  /*
   * Note [B3 Thunk Entry Indirection Collapse]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The old `enterIndirectee` carried the whole `ApStack` suspension
   * re-claim inline (282 B of `Code`), so the single hottest lazy path —
   * re-entering an evaluated thunk, which funnels `enter` straight into
   * `enterIndirectee` — could not inline under HotSpot C2 `FreqInlineSize`
   * (325 B) or Graal's budget once warm. The suspension arm below is the
   * verbatim moved block (same reserve-first order, same single-word
   * claim CAS, same ABA re-read, same reserve/revert discipline, same
   * `ThunkUpdate` push pairing, same `f.r[0]`/stack postconditions on
   * every exit); only plain evaluated values, `RaiseClosure`s, and the
   * scalar markers stay inline, so the hot hit collapses to the marker
   * checks plus one unbox. 100% general-purpose: the outline fires on
   * closure shape only (suspension vs value), never on a benchmark,
   * symbol, or posture name (INV-QUAL-006). Claim/revert/wakeup
   * ordering, `VarHandle` JMM pairing, async-exception revert, and the
   * explicit-stack representation are untouched (INV-RTS-002/004,
   * INV-STACK-001..005). A hot suspension resume may still inline this
   * helper at its own site; the common value hit never pays for it.
   * See Note [Thunk Single-Word Claim-Publish-Revert].
   */

  /**
   * Cold suspension-resume arm of {@link #enterIndirectee} (See Note [B3
   * Thunk Entry Indirection Collapse]): verbatim out-of-line half of the
   * old inline arm — W7-2 update claim over the suspension, R3-4
   * single-word blackholing CAS, R3F-7 reserve-first order, R3FU-2 spill
   * headroom, ABA re-read with witness retry, post-claim UPDATE reserve
   * with un-claim, and the `ThunkUpdate` push/`ap.entry()` transfer.
   */
  private int enterSuspendedApStack(Fiber f, Object raw, ApStack ap) {
    // W7-2: entering a suspended stack claims an update on this thunk
    // first (GHC stg_AP_STACK entry pushes an update frame). The resumed
    // computation runs above the UPDATE frame, so completing it updates
    // this thunk with the value and a second force shares it.
    //
    // R3-4: claim the thunk first (GHC Apply.cmm:686-698 blackholes
    // AP_STACK on entry), so two fibers cannot run its frames twice. A
    // lost CAS means another fiber claimed or published first: retry
    // enter (park on its black hole, or share the new payload).
    //
    // R3F-7: reserve the whole chunk plus the UPDATE frame before the
    // claim (GHC Apply.cmm:683 STK_CHK_ENTER precedes the blackholing
    // CAS). A mid-restore overflow would unwind through already-restored
    // frames, letting a restored catch handle StackOverflow inside the
    // resumed computation; failing here raises at entry with the
    // suspension intact. The post-claim 2-slot UPDATE reserve below is
    // kept: it is infallible on a fresh snapshot and preserves R3-4's
    // un-claim path.
    //
    // R3FU-2: the second +2 is segment-spill headroom. Fiber.reserve
    // checks the limit before it spills, and spillSegment then pushes a
    // 2-slot underflow frame (SavedSegment + UnderflowFrame) the check
    // did not count; without headroom the per-frame restores can run up
    // to 2 slots over the limit mid-restore (spill is ref-lane only, so
    // the word count is unchanged).
    if (!f.reserve(ap.wordsToRestore(), ap.refsToRestore() + 2 + 2)) {
      return f.reserveFailed();
    }
    ContendedBlackhole claim = new ContendedBlackhole();
    claim.owner = f;
    claim.displaced = raw;
    if (!STATE_OR_PAYLOAD.compareAndSet(this, raw, claim)) {
      f.r[0] = this;
      return Abi.ENTER;
    }
    if (STATE_OR_PAYLOAD.getAcquire(this) != claim) {
      // ABA: a publish landed between our state read and the won CAS,
      // so the snapshot is stale. Restore the current payload and
      // retry; the spurious claim costs at most a spurious park.
      // R3F-4: the re-read acquires, pairing with that publish.
      //
      // W189-05: only a published value is re-shared. A revert (or a
      // test-seam plant) that won the race leaves UNEVAL or a black
      // hole: publishing that snapshot would install a corrupt
      // indirection over a sentinel, so re-resolve instead (never
      // publish a non-value).
      Object current = STATE_OR_PAYLOAD.getAcquire(this);
      if (current == UNEVAL_SENTINEL
          || current instanceof Fiber
          || current instanceof ContendedBlackhole) {
        f.r[0] = this;
        return Abi.ENTER;
      }
      publish(current);
      f.r[0] = this;
      return Abi.ENTER;
    }
    if (!f.reserve(0, 2)) {
      // No room for the UPDATE frame: un-claim, leaving the intact
      // suspension for a fiber with room (the overflow still raises).
      publish(ap);
      return f.reserveFailed();
    }
    f.pushR(this);
    f.pushInfo(ThunkUpdate.frame());
    CausalJfrTelemetry.onManualUpdatePush(f, this);
    f.next = ap.entry();
    f.r[0] = null;
    return Abi.CONTINUE;
  }

  /** BH-6 re-entry frame: enter the inner updatee before its continuation. */
  public static Info enterUpdateeFrame() {
    return EnterUpdatee.frame();
  }

  /** Frame holding one Thunk; run enters it. One ref slot under the Info. */
  public static final class EnterUpdatee extends Code {
    private EnterUpdatee() {}

    private static final EnterUpdatee CODE = new EnterUpdatee();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "<enter-updatee>", 0, 0, 0, 1);

    public static Info frame() {
      return FRAME;
    }

    @Override
    public int run(int label, Fiber f) {
      f.popR();
      Object raw = f.popR();
      if (!(raw instanceof Thunk thunk)) {
        return f.fault("ENTER-UPDATEE without a Thunk");
      }
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public int unwind(Fiber f) {
      f.popR();
      f.popR();
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }
}
