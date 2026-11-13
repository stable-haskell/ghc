// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.IdentityHashMap;
import java.util.List;

/**
 * Weak pointers ({@code mkWeak#}, {@code mkWeakNoFinalizer#},
 * {@code addCFinalizerToWeak#}, {@code deRefWeak#}, {@code finalizeWeak#}).
 *
 * <p>A {@code Weak} is a self-contained heap object carrying an ephemeron
 * triple (key, value, Haskell finalizer action) plus a newest-first stack of
 * C finalizers. Liveness is decided by the RTS Haskell reachability pass
 * ({@link WeakTrace}) only: the key/value/action fields are never semantic
 * roots, the registry below is {@code NON-semantic} administrative storage,
 * and no {@code java.lang.ref.WeakReference} is used anywhere in this file
 * (FORK-2 / INV-HEAP-003).
 *
 * <p>Frozen seam (coordinator-owned; never silently widened). Each entry
 * returns a dispatcher status and publishes results in the fiber lanes:
 * <ul>
 *   <li>{@link #mk} {@code (Fiber,key,value,action)}: {@code r[0]} is the new
 *       wrapper, status {@link Abi#RETURN} (or a {@link Abi#YIELD} bounce when
 *       the registry crosses its trigger; results are still in the lanes).
 *   <li>{@link #mkNoFinalizer} {@code (Fiber,key,value)}: same, with no action.
 *   <li>{@link #addC} {@code (Fiber,fp,ptr,flag,env,weak)}: {@code w[0]} is 1
 *       on success, 0 when the weak is already dead. Status {@code RETURN}
 *       (or trigger {@code YIELD}).
 *   <li>{@link #deRef} {@code (Fiber,weak)}: live reads {@code w[0]=1} plus
 *       the value in {@code r[0]}; dead reads {@code w[0]=0} plus the canonical
 *       {@link #DUMMY} in {@code r[0]}. Never clears, never enters.
 *   <li>{@link #finalizeExplicit} {@code (Fiber,weak)}: the single claim
 *       winner marks {@code DEAD} first, runs the due C finalizers
 *       synchronously, then reports {@code w[0]=1} plus the Haskell action in
 *       {@code r[0]}; losers, dead weaks, and live-without-action weaks report
 *       {@code w[0]=0} plus {@link #DUMMY}. A zero flag therefore never implies
 *       death by itself.
 * </ul>
 *
 * <p>Creation never enters the key, value, or action: they are stored
 * verbatim. Object-lane arguments are kind-validated without forcing and fail
 * closed with a fiber fault before insertion (M2: keys/values must be
 * recognized guest heap objects, actions must be callable {@code
 * Thunk}/{@code Pap}/{@code ApStack}; R3-R2: {@code Con} is rejected, aligned
 * with {@link Apply#applyVoid} which refuses non-function values); a {@code
 * null} fiber is a programming error and throws.
 *
 * <p>Memory order (INV-RTS-004): one {@code LIVE -> DEAD} transition per
 * instance through a {@link VarHandle} compare-and-set; every read is an
 * acquire; exactly one claimant wins. {@link #addC} serializes against the
 * claim under the instance monitor (dead returns 0 without prepending, live
 * prepends newest-first and returns 1). The explicit path and the pass path
 * ({@link WeakTrace}) claim under the same monitor, so the C-finalizer list
 * is committed exactly once per instance. The winner freezes the triple into
 * its delivery record and nulls the holder fields under the same monitor at
 * its safe point; live readers hold the monitor across the state check and
 * the field read, so they never observe the clear.
 *
 * <p>C finalizers (no-libdw profile only): {@code fp} must be exactly one of
 * the two nonzero {@code PURE} tokens dispensed by {@link LibdwDisabled}
 * ({@code &libdwPoolRelease}, {@code &backtraceFree}); every unknown, data,
 * or malformed function address is refused. Only flag 0 (one-pointer call
 * {@code fptr(ptr)}) is admitted; a nonzero flag needs a two-pointer call,
 * which is general FFI and is refused, as is a malformed {@code ptr} or
 * {@code env}. Synchronous C calls preserve both errno channels by
 * construction (the callees never touch errno) and are covered by
 * {@code WeakCheck}.
 *
 * <p>Registry: strong administrative retention of every created wrapper until
 * it is swept after death. Retention here is explicitly {@code NON-semantic}:
 * the pass iterates the registry to find candidates but never treats
 * registry membership as liveness. Growth past {@code max(256, 2 * live size
 * after the last pass)} records a pending pass and bounces with
 * {@link Abi#YIELD} while preserving the frozen completed-operation
 * {@code ResumePoint} in {@code f.next} (M1: never replaced with
 * {@code topInfo}; never a silent {@code RETURN} while pending, even with an
 * empty stack). Pass materialization/service stays coordinator-owned. The
 * hard cap ({@link #HARD_CAP}) refuses loudly only after a failed pass; the
 * exit-code mapping stays coordinator-owned.
 *
 * <p>Lock order: the registry monitor and instance monitors are never nested
 * (always sequential), so the pass and mutators cannot deadlock.
 */
public final class Weak {
  /** Canonical dead-slot filler: never {@code null}, never a guest value. */
  public static final Object DUMMY = new DeadValue();

  private static final class DeadValue {
    @Override
    public String toString() {
      return "Weak#<dead>";
    }
  }

  static final int LIVE = 0;
  static final int DEAD = 1;

  private static final VarHandle STATE;

  static {
    try {
      STATE = MethodHandles.lookup().findVarHandle(Weak.class, "state", int.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** Minimum registry size that records a pending pass. */
  public static final int TRIGGER_MIN = 256;
  /** Registry hard cap; loud refusal only after a failed pass. */
  public static final int HARD_CAP = 16384;

  /**
   * Strong administrative retention, {@code NON-semantic} storage. Guarded by
   * its own monitor. Entries leave only through death sweeps.
   */
  private static final ArrayList<Weak> REGISTRY = new ArrayList<>();
  /** Live registry size after the last completed pass. Guarded by {@link #REGISTRY}. */
  private static int sizeAfterLastPass;
  /** A pass is owed. Set by mutators, cleared by the pass. */
  private static volatile boolean pendingPass;
  /** The last pass aborted. Arms the hard-cap refusal. */
  private static volatile boolean lastPassFailed;

  private int state = LIVE;
  /**
   * Ephemeron triple. Guarded by this instance monitor. Written once at
   * construction (visible via the registry monitor at insert), nulled exactly
   * once by the single death winner at its safe point (pass deferred clear or
   * explicit finalize) so a Haskell-retained wrapper cannot pin the dead graph.
   * Live readers hold the monitor across the state check and the field read.
   */
  private Object key;
  private Object value;
  /** Haskell finalizer action, or {@code null} for {@code mkWeakNoFinalizer#}. */
  private Object action;
  /** Newest-first C finalizers. Guarded by this instance monitor. */
  private final ArrayDeque<CFinalizer> cFinalizers = new ArrayDeque<>();

  /** One attached C finalizer: function plus its frozen operands. */
  public static final class CFinalizer {
    public final Addr fp;
    public final Addr ptr;
    public final long flag;
    public final Addr env;

    CFinalizer(Addr fp, Addr ptr, long flag, Addr env) {
      this.fp = fp;
      this.ptr = ptr;
      this.flag = flag;
      this.env = env;
    }
  }

  private Weak(Object key, Object value, Object action) {
    this.key = key;
    this.value = value;
    this.action = action;
  }

  /** Acquire-read of the liveness bit (FORK-7: the last-pass bit). */
  int stateAcquire() {
    return (int) STATE.getAcquire(this);
  }

  Object key() {
    synchronized (this) {
      return key;
    }
  }

  Object value() {
    synchronized (this) {
      return value;
    }
  }

  Object action() {
    synchronized (this) {
      return action;
    }
  }

  /**
   * Freeze the triple under the instance monitor. Called by the single death
   * winner before {@link #clearTriple}: returns {@code [key, value, action]}.
   */
  static Object[] freezeTriple(Weak w) {
    synchronized (w) {
      return new Object[] {w.key, w.value, w.action};
    }
  }

  /**
   * Null the triple under the instance monitor. Called exactly once by the
   * single death winner (pass deferred clear or explicit finalize) after it
   * has frozen the triple into its delivery record. Live weaks are never
   * cleared; live readers hold the monitor so they never observe the nulls.
   */
  static void clearTriple(Weak w) {
    synchronized (w) {
      w.key = null;
      w.value = null;
      w.action = null;
    }
  }

  /** Number of attached C finalizers (test observable). */
  int cFinalizerCount() {
    synchronized (this) {
      return cFinalizers.size();
    }
  }

  /** Newest-first copy of the attached C finalizers (test observable). */
  static List<CFinalizer> peekCFinalizers(Weak w) {
    synchronized (w) {
      return new ArrayList<>(w.cFinalizers);
    }
  }

  /**
   * M2 creation gate: recognized guest heap objects (pointer shapes) for
   * {@code mkWeak#} keys and values. Instanceof only, never forcing (no enter,
   * no payload read, no state change). Anything else (plain {@code Object},
   * JDK values, descriptors, administrative handles) faults before insertion.
   */
  private static boolean isHeapValue(Object o) {
    return o instanceof Con
        || o instanceof Pap
        || o instanceof Thunk
        || o instanceof Thunk.RaiseClosure
        || o instanceof MutVar
        || o instanceof MVar
        || o instanceof TVar
        || o instanceof HsArray
        || o instanceof ByteArray
        || o instanceof Addr
        || o instanceof HsException
        || o instanceof Weak
        || o instanceof ApStack
        // Pinned native parity (D3): mkWeakThreadId keys the TSO itself
        // (Conc/Sync.hs:662-665), so the ThreadId# holder is a legal weak
        // key/value here; its liveness resolves to captured-fiber retention
        // in the pass, never to holder markedness.
        || o instanceof ThreadId;
  }

  /**
   * M2 creation gate: callable finalizer actions for {@code mkWeak#}.
   * {@link Thunk} (suspended IO, enterable), {@link Pap} (partial application),
   * and {@link ApStack} (suspended computation) are callable. R3-R2: {@link
   * Con} is rejected, aligned with {@link Apply#applyVoid} which faults on a
   * non-function value (a delivered finalizer is void-applied, never a bare
   * data value). Instanceof only, never forcing. Data values, cells, handles,
   * descriptors, and JDK values fault before insertion.
   */
  private static boolean isCallableAction(Object o) {
    return o instanceof Thunk
        || o instanceof Pap
        || o instanceof ApStack;
  }

  /**
   * {@code mkWeak#}: store the triple verbatim (never entered) and publish the
   * wrapper in {@code r[0]}. Fails closed on a malformed object lane.
   */
  public static int mk(Fiber f, Object key, Object value, Object action) {
    if (f == null) {
      throw new NullPointerException("mkWeak# fiber");
    }
    if (key == null || value == null || action == null) {
      return f.fault("REFUSED: mkWeak# needs a non-null key, value, and finalizer action");
    }
    if (!isHeapValue(key)) {
      return f.fault("REFUSED: mkWeak# key must be a heap object, got "
          + key.getClass().getName());
    }
    if (!isHeapValue(value)) {
      return f.fault("REFUSED: mkWeak# value must be a heap object, got "
          + value.getClass().getName());
    }
    if (!isCallableAction(action)) {
      return f.fault("REFUSED: mkWeak# finalizer action must be callable"
          + " (Thunk/Pap/ApStack), got " + action.getClass().getName());
    }
    Weak w = new Weak(key, value, action);
    int trigger = insert(w, f);
    if (trigger < 0) {
      return Abi.FAULT;
    }
    Thunk.touch(key);
    Thunk.touch(value);
    Thunk.touch(action);
    f.r[0] = w;
    return bounceIfTriggered(f, trigger);
  }

  /**
   * {@code mkWeakNoFinalizer#}: store key and value verbatim (never entered)
   * and publish the wrapper in {@code r[0]}.
   */
  public static int mkNoFinalizer(Fiber f, Object key, Object value) {
    if (f == null) {
      throw new NullPointerException("mkWeakNoFinalizer# fiber");
    }
    if (key == null || value == null) {
      return f.fault("REFUSED: mkWeakNoFinalizer# needs a non-null key and value");
    }
    if (!isHeapValue(key)) {
      return f.fault("REFUSED: mkWeakNoFinalizer# key must be a heap object, got "
          + key.getClass().getName());
    }
    if (!isHeapValue(value)) {
      return f.fault("REFUSED: mkWeakNoFinalizer# value must be a heap object, got "
          + value.getClass().getName());
    }
    Weak w = new Weak(key, value, null);
    int trigger = insert(w, f);
    if (trigger < 0) {
      return Abi.FAULT;
    }
    Thunk.touch(key);
    Thunk.touch(value);
    f.r[0] = w;
    return bounceIfTriggered(f, trigger);
  }

  /**
   * Insert under the registry monitor. Returns the post-insert size, or -1
   * after recording a fault (hard cap reached after a failed pass).
   */
  private static int insert(Weak w, Fiber f) {
    synchronized (REGISTRY) {
      if (REGISTRY.size() >= HARD_CAP && lastPassFailed) {
        f.fault("REFUSED: weak registry hard cap " + HARD_CAP + " reached after a failed pass");
        return -1;
      }
      REGISTRY.add(w);
      return REGISTRY.size();
    }
  }

  /**
   * Registry trigger check (sequential with, never nested in, instance
   * monitors). Past the trigger the pending pass is recorded and the caller
   * bounces with {@link Abi#YIELD} while preserving the frozen
   * completed-operation {@code ResumePoint} in {@code f.next} (M1): an
   * installed {@code f.next} is never replaced with {@code topInfo}, and the
   * helper never returns {@code RETURN} while a pass is pending, even with an
   * empty stack (that path faults closed instead). Emitted code installs the
   * resume before the call; the {@code null}-{@code f.next} fallback below
   * materializes from the return address only for direct-call/test use. Pass
   * materialization/service stays coordinator-owned (wired at
   * {@link Abi#BLOCK}).
   * Boundary (REV2): size {@code T} returns, {@code T+1} yields, uniformly
   * for the trigger ({@code > threshold} yields) and the hard cap
   * ({@code > HARD_CAP} yields; refusal stays in {@link #insert}).
   */
  private static int bounceIfTriggered(Fiber f, int size) {
    int threshold;
    int minTrigger = Boolean.getBoolean("ghcjvm.allowUserFfi") ? 8192 : TRIGGER_MIN;
    synchronized (REGISTRY) {
      threshold = Math.max(minTrigger, sizeAfterLastPass * 2);
      if (size <= threshold && size <= HARD_CAP) {
        return Abi.RETURN;
      }
      pendingPass = true;
    }
    if (Dispatcher.hasResumeNext(f.next)) {
      return Abi.YIELD;
    }
    if (f.next != null) {
      return f.fault("REFUSED: weak trigger needs a ResumePoint in f.next"
          + " (got kind " + f.next.kind + " " + f.next.name + ")");
    }
    if (f.stackDepthRefs() == 0) {
      return f.fault("REFUSED: weak trigger with an empty stack and no ResumePoint in f.next");
    }
    f.next = f.topInfo();
    return Abi.YIELD;
  }

  /** M1: {@code addC} publishes only {@code w[0]}; clear stale reference lanes. */
  private static void clearStaleRefs(Fiber f) {
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = null;
    }
  }

  /**
   * {@code addCFinalizerToWeak#}: serialize against the death claim. Dead
   * reports {@code w[0]=0} without prepending; live prepends newest-first and
   * reports {@code w[0]=1}. Only the two no-libdw one-pointer finalizers with
   * flag 0 are admitted; everything else fails closed. Success paths clear
   * stale {@code r[]} lanes (M1 owner duty); pass service stays
   * coordinator-owned.
   */
  public static int addC(Fiber f, Object fp, Object ptr, long flag, Object env, Object weak) {
    if (f == null) {
      throw new NullPointerException("addCFinalizerToWeak# fiber");
    }
    if (!(weak instanceof Weak w)) {
      return f.fault("REFUSED: addCFinalizerToWeak# on a non-Weak value");
    }
    if (!(fp instanceof Addr fn)) {
      return f.fault("REFUSED: addCFinalizerToWeak# function is not an Addr");
    }
    if (!(ptr instanceof Addr parg)) {
      return f.fault("REFUSED: addCFinalizerToWeak# data pointer is not an Addr");
    }
    if (!(env instanceof Addr earg)) {
      return f.fault("REFUSED: addCFinalizerToWeak# env pointer is not an Addr");
    }
    boolean userNativeCFin =
        Boolean.getBoolean("ghcjvm.allowUserFfi") && fn.profile() == Addr.Profile.NATIVE;
    if (!isPoolRelease(fn) && !isBacktraceFree(fn) && !userNativeCFin) {
      return f.fault("REFUSED: addCFinalizerToWeak# unknown function address"
          + " (only the two no-libdw finalizers)");
    }
    if (flag != 0 && !userNativeCFin) {
      return f.fault("REFUSED: addCFinalizerToWeak# nonzero flag needs a two-pointer"
          + " call (no general FFI)");
    }
    synchronized (w) {
      if (w.stateAcquire() == DEAD) {
        f.w[0] = 0;
        clearStaleRefs(f);
        return Abi.RETURN;
      }
      w.cFinalizers.addFirst(new CFinalizer(fn, parg, flag, earg));
    }
    f.w[0] = 1;
    clearStaleRefs(f);
    int size;
    synchronized (REGISTRY) {
      size = REGISTRY.size();
    }
    return bounceIfTriggered(f, size);
  }

  /**
   * {@code deRefWeak#}: read the last-pass bit. Live reports {@code w[0]=1}
   * plus the value; dead reports {@code w[0]=0} plus {@link #DUMMY}. Never
   * clears, never enters, never returns a bare {@code null} for the value.
   * The state check and the value read hold the instance monitor so a live
   * reader never observes the winner's safe-point clear (no dummy under
   * flag 1, no bare null).
   */
  public static int deRef(Fiber f, Object weak) {
    if (f == null) {
      throw new NullPointerException("deRefWeak# fiber");
    }
    if (!(weak instanceof Weak w)) {
      return f.fault("REFUSED: deRefWeak# on a non-Weak value");
    }
    synchronized (w) {
      if (w.stateAcquire() == DEAD) {
        f.w[0] = 0;
        f.r[0] = DUMMY;
        return Abi.RETURN;
      }
      f.w[0] = 1;
      f.r[0] = w.value;
      return Abi.RETURN;
    }
  }

  /**
   * {@code finalizeWeak#}: the single claim winner marks {@code DEAD} before
   * the synchronous C calls, freezes the triple into locals, clears the holder
   * fields at this safe point (a retained wrapper must not pin the dead graph),
   * publishes the frozen Haskell action first ({@code w[0]=1}, or {@code w[0]=0}
   * plus {@link #DUMMY} for a weak without an action), then runs the due C
   * finalizers newest-first through their narrow one-pointer dispatchers, and
   * finally drops the registry entry. Losers and dead weaks report {@code w[0]=0}
   * plus {@link #DUMMY}. The C backing is pre-staged before the winning
   * CAS (M3), so allocation failure leaves the weak LIVE instead of orphaning
   * claimed work.
   */
  public static int finalizeExplicit(Fiber f, Object weak) {
    if (f == null) {
      throw new NullPointerException("finalizeWeak# fiber");
    }
    if (!(weak instanceof Weak w)) {
      return f.fault("REFUSED: finalizeWeak# on a non-Weak value");
    }
    List<CFinalizer> due;
    Object frozenAction;
    synchronized (w) {
      if (w.stateAcquire() != LIVE) {
        f.w[0] = 0;
        f.r[0] = DUMMY;
        return Abi.RETURN;
      }
      due = new ArrayList<>(w.cFinalizers);
      // D-099: validate before the winning claim so a refusal leaves the
      // weak LIVE with its action intact instead of dropping it post-claim.
      validateCFinalizers(due);
      int witness = (int) STATE.compareAndExchange(w, LIVE, DEAD);
      if (witness != LIVE) {
        f.w[0] = 0;
        f.r[0] = DUMMY;
        return Abi.RETURN;
      }
      frozenAction = w.action;
      w.cFinalizers.clear();
      w.key = null;
      w.value = null;
      w.action = null;
    }
    // D-164: publish the Haskell action BEFORE the C downcalls below, so a
    // throwing finalizer can never drop it; per-finalizer containment lives
    // inside runCFinalizers and the sweep still runs afterwards.
    // Cf. Scheduler's finalizer-swallow: a dead weak's action never kills
    // its neighbors.
    if (frozenAction == null) {
      f.w[0] = 0;
      f.r[0] = DUMMY;
    } else {
      f.w[0] = 1;
      f.r[0] = frozenAction;
    }
    try {
      runCFinalizers(due);
    } catch (RuntimeException ignored) {
      // D-164: defense in depth — per-finalizer containment inside
      // runCFinalizers already kept every remaining finalizer running
      // (pre-claim refusals still throw above via validateCFinalizers with
      // the weak left LIVE).
    }
    sweepOne(w);
    return Abi.RETURN;
  }

  /**
   * Run due C finalizers newest-first.
   *
   * <p>D-056: with {@code -Dghcjvm.allowUserFfi=true} and a {@link
   * Addr.Profile#NATIVE} function pointer, the finalizer is a real C call
   * through {@link MallocOps#invokeCFinalizer} (flag 0: one-address call,
   * nonzero: two-address call); the device errno is preserved across it
   * (INV-FFI-002). Otherwise any nonzero flag or unknown function is an
   * admission breach (refused pre-claim by {@link #validateCFinalizers},
   * never reaching here through the claim paths); the known
   * pool-release/backtrace-free narrow dispatchers ignore their pointer
   * and never touch errno.
   *
   * <p>D-164: per-finalizer containment — a single throwing finalizer must
   * not drop the remaining C finalizers on the same weak. The {@code
   * try/catch (RuntimeException)} wraps EACH individual finalizer
   * invocation inside the newest-first loop (continuing with the rest),
   * never the whole list at once. Callers publish the Haskell action
   * before calling here, so a throwing downcall drops neither the older
   * finalizers nor the action.
   */
  static void runCFinalizers(List<CFinalizer> due) {
    for (CFinalizer c : due) {
      try {
        if (Boolean.getBoolean("ghcjvm.allowUserFfi") && c.fp.profile() == Addr.Profile.NATIVE) {
          MallocOps.invokeCFinalizer(c.fp, c.ptr, c.flag, c.env);
          continue;
        }
        if (c.flag != 0) {
          throw new IllegalStateException("REFUSED: Weak C finalizer with nonzero flag"
              + " (no two-pointer call)");
        }
        if (isPoolRelease(c.fp)) {
          LibdwDisabled.callPoolRelease(c.fp, c.ptr);
        } else if (isBacktraceFree(c.fp)) {
          LibdwDisabled.callBacktraceFree(c.fp, c.ptr);
        } else {
          throw new IllegalStateException(
              "REFUSED: Weak C finalizer through an unknown function address");
        }
      } catch (RuntimeException swallowed) {
        // D-164: contained — keep running the remaining C finalizers on
        // this same weak instead of dropping them after the clear.
      }
    }
  }

  /**
   * D-099: validate due C finalizer flags/symbols WITHOUT running them.
   * Mirrors {@link #runCFinalizers}' refusal conditions exactly, so callers
   * validate before the winning claim: a refusal then leaves the weak LIVE
   * (nothing claimed, swept, or nulled) instead of dropping the claimed
   * Haskell action after the claim already won.
   */
  static void validateCFinalizers(List<CFinalizer> due) {
    for (CFinalizer c : due) {
      if (Boolean.getBoolean("ghcjvm.allowUserFfi") && c.fp.profile() == Addr.Profile.NATIVE) {
        continue;
      }
      if (c.flag != 0) {
        throw new IllegalStateException("REFUSED: Weak C finalizer with nonzero flag"
            + " (no two-pointer call)");
      }
      if (isPoolRelease(c.fp) || isBacktraceFree(c.fp)) {
        continue;
      }
      throw new IllegalStateException(
          "REFUSED: Weak C finalizer through an unknown function address");
    }
  }

  /**
   * D-099 batch pre-validation: validate this weak's C finalizers without
   * claiming, so a multi-weak batch throws before ANY weak is claimed.
   */
  void validateCFinalizers() {
    List<CFinalizer> due;
    synchronized (this) {
      due = new ArrayList<>(cFinalizers);
    }
    validateCFinalizers(due);
  }

  private static boolean isPoolRelease(Addr a) {
    return a.profile() == Addr.Profile.PURE
        && a.token == LibdwDisabled.poolReleaseAddress().token;
  }

  private static boolean isBacktraceFree(Addr a) {
    return a.profile() == Addr.Profile.PURE
        && a.token == LibdwDisabled.backtraceFreeAddress().token;
  }

  // ------------------------------------------------------- pass/test seams

  /** Whether a pass is owed (registry trigger). */
  static boolean isPendingPass() {
    return pendingPass;
  }

  /** Current registry size, live plus unswept (test observable). */
  static int registrySize() {
    synchronized (REGISTRY) {
      return REGISTRY.size();
    }
  }

  /** Whether the last pass aborted (test observable). */
  static boolean lastPassFailed() {
    return lastPassFailed;
  }

  /**
   * Bounded copy of the registry for the pass. The copy is administrative
   * iteration state, never a semantic root: membership confers no liveness.
   */
  static List<Weak> snapshotRegistry() {
    synchronized (REGISTRY) {
      return new ArrayList<>(REGISTRY);
    }
  }

  /**
   * Claim {@code LIVE -> DEAD} under the instance monitor. Single winner;
   * losers observe a previous claim (explicit or pass) and must not double
   * schedule.
   */
  static boolean claimDead(Weak w) {
    synchronized (w) {
      return (int) STATE.compareAndExchange(w, LIVE, DEAD) == LIVE;
    }
  }

  /** Take and clear the attached C finalizers under the instance monitor. */
  static List<CFinalizer> takeCFinalizers(Weak w) {
    synchronized (w) {
      List<CFinalizer> due = new ArrayList<>(w.cFinalizers);
      w.cFinalizers.clear();
      return due;
    }
  }

  /**
   * M3 pre-staged pass claim: snapshot, allocate, claim, and clear atomically
   * under the instance monitor, with every allocation before the winning CAS,
   * so allocation failure leaves the weak LIVE (retryable next pass) and never
   * orphans claimed work. Returns the frozen {@link WeakTrace.Death} delivery
   * record on a win, {@code null} on a loss (another claim won first). The
   * caller pre-sizes its output lists so publishing the record grows nothing.
   */
  static WeakTrace.Death claimPassDeath(Weak w) {
    synchronized (w) {
      if (w.stateAcquire() != LIVE) {
        return null;
      }
      Object[] triple = new Object[] {w.key, w.value, w.action};
      ArrayList<CFinalizer> due = new ArrayList<>(w.cFinalizers);
      // D-099: validate before the winning claim so a refusal leaves the
      // weak LIVE (retryable next pass) instead of dropping the Death
      // record's Haskell action after the claim already won.
      validateCFinalizers(due);
      WeakTrace.Death death =
          new WeakTrace.Death(w, triple[0], triple[1], triple[2], due);
      int witness = (int) STATE.compareAndExchange(w, LIVE, DEAD);
      if (witness != LIVE) {
        return null;
      }
      w.cFinalizers.clear();
      w.key = null;
      w.value = null;
      w.action = null;
      return death;
    }
  }

  /** Drop one wrapper from the registry (explicit-finalize cleanup). */
  private static void sweepOne(Weak w) {
    synchronized (REGISTRY) {
      REGISTRY.remove(w);
    }
  }

  /** Drop every claimed death from the registry after a completed pass. */
  static void sweepDead(List<Weak> dead) {
    if (dead.isEmpty()) {
      return;
    }
    IdentityHashMap<Weak, Boolean> gone = new IdentityHashMap<>();
    for (Weak w : dead) {
      gone.put(w, Boolean.TRUE);
    }
    synchronized (REGISTRY) {
      REGISTRY.removeIf(gone::containsKey);
    }
  }

  /**
   * Record the pass outcome: refresh the trigger baseline, arm or disarm the
   * hard-cap refusal, and clear the pending flag. Called exactly once per
   * pass, after the deferred clear (or after an abort, with no clears).
   */
  static void notePass(boolean failed, int liveSize) {
    synchronized (REGISTRY) {
      sizeAfterLastPass = liveSize;
      lastPassFailed = failed;
      pendingPass = false;
    }
  }

  /**
   * M1 hook: record an explicitly requested pass (the {@code performGC}
   * route half). Sets the same owed flag the registry trigger sets, so the
   * next BLOCK-boundary service ({@link #servicePassIfOwed}) runs one real
   * collection even with an empty registry. The requesting primop itself
   * (Spec/Primops/admission/dispatch) stays coordinator-owned: it must call
   * here and then reach a BLOCK boundary — never collect in mutator
   * context. Idempotent: coalesces with a trigger-owed pass.
   */
  static void requestPass() {
    synchronized (REGISTRY) {
      pendingPass = true;
    }
  }

  /**
   * Goal 0027 {@code performGC} RTS entry: the generated {@code
   * performMajorGC} / {@code performBlockingMajorGC} / {@code performGC}
   * lowering calls here after spilling live caller locals onto the Haskell
   * stack (INV-STACK-003) and installing a resume point. Stale reference
   * registers are cleared first so dead references sitting in caller
   * registers are not retained across the safe point, then the owed pass is
   * recorded. The pass itself runs at the next serviced boundary (YIELD
   * with a resume descriptor, or BLOCK), never here in mutator context.
   * Returns {@link Abi#YIELD} so the fiber parks and the scheduler services
   * the owed pass before resuming it.
   *
   * @throws NullPointerException when {@code f} is null
   */
  public static int performGc(Fiber f) {
    if (f == null) {
      throw new NullPointerException("performGC fiber");
    }
    Arrays.fill(f.r, null);
    f.next = ContinueResume.frame();
    requestPass();
    return Abi.YIELD;
  }

  /**
   * M1 hook: run one owed collection at a BLOCK boundary, or do nothing.
   * When a pass is owed (registry trigger or {@link #requestPass}), runs
   * the real semantic pass over the live scheduler via {@link
   * ThreadCensus#collectRuntime} and returns its result (claimed deaths
   * ride in {@code result.pass.deathRecords} for the coordinator-owned
   * finalizer follow-up; C finalizers already ran synchronously inside the
   * pass). When no pass is owed, returns {@code null} without running
   * anything.
   *
   * <p>Call only with the world stopped at a GC safe point: the
   * single-cap owner at the BLOCK boundary first, holding no locks.
   * {@code parked} is the BLOCK-boundary fiber ({@link FiberState#BLOCKED}
   * with a resume descriptor); anything else is refused loudly by the pass
   * gate and propagates. Never call in mutator context (in particular,
   * never from {@code mk}/{@code mkNoFinalizer}/{@code addC}): crossing
   * the trigger only records the owed pass, and collection waits for the
   * BLOCK boundary.
   *
   * @return the collection result, or {@code null} when no pass was owed
   * @throws NullPointerException when {@code sched} or {@code parked} is null
   * @throws IllegalStateException when a pass is owed but the pass gate
   *     refuses {@code parked}
   */
  static ThreadCensus.CollectResult servicePassIfOwed(Scheduler sched, Fiber parked) {
    if (sched == null || parked == null) {
      throw new NullPointerException("Weak.servicePassIfOwed");
    }
    if (!pendingPass) {
      return null;
    }
    return ThreadCensus.collectRuntime(sched, parked);
  }

  /** Test isolation: drop the registry and reset pass bookkeeping. */
  static void resetForTest() {
    synchronized (REGISTRY) {
      REGISTRY.clear();
      sizeAfterLastPass = 0;
      pendingPass = false;
      lastPassFailed = false;
    }
  }
}
