// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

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
 * instance through a {@link VarHandle} release store under the instance
 * monitor (See Note [Weak monitor-held claim store]); every read is an
 * acquire; exactly one claimant wins. {@link #addC} serializes against the
 * claim under the instance monitor (dead returns 0 without prepending, live
 * prepends newest-first and returns 1). The explicit path and the pass path
 * ({@link WeakTrace}) claim under the same monitor, so the C-finalizer list
 * is committed exactly once per instance. The winner freezes the triple into
 * its delivery record and nulls the holder fields under the same monitor at
 * its safe point; live readers hold the monitor across the state check and
 * the field read, so they never observe the clear.
 *
 * <p>C finalizers: {@code fp} must be one of the two nonzero {@code PURE}
 * tokens dispensed by {@link LibdwDisabled} ({@code &libdwPoolRelease},
 * {@code &backtraceFree}), the pinned libc {@code &free} address
 * ({@link MallocOps#finalizerFreeAddress}, materialized unconditionally for
 * {@code newForeignPtr free p}), or — under {@code ghcjvm.allowUserFfi} — any
 * unstamped {@code NATIVE} function address (stamped released wrappers are
 * refused stale first, weak234); every other unknown, data, or malformed
 * function address is refused. Flag 0 (one-pointer call {@code fptr(ptr)})
 * is admitted for every admitted shape; a nonzero flag (two-pointer call
 * {@code fptr(env, ptr)}, the {@code addForeignPtrFinalizerEnv} form) is
 * admitted for the pinned {@code &free} and user-native shapes and refused
 * for the no-libdw tokens, as is a malformed {@code ptr} or {@code env}.
 * Synchronous C calls preserve both errno channels by construction (the
 * callees never touch errno) and are covered by {@code WeakCheck}.
 *
 * <p>A live registered Haskell {@code wrapper} adjustor whose descriptor
 * is exactly {@code vp} or {@code vpp} (void return included) is admitted
 * at attach
 * (registration is lawful) with its entry snapshot frozen on the
 * {@link CFinalizer}; actually finalizing it never invokes the stub and
 * instead takes the fatal GHC prohibition path (see Note [C finalizer
 * Haskell wrapper prohibition] in {@code MallocOps}). Unknown, stale, and
 * signature-incompatible wrapper addresses keep their fail-closed
 * refusals at attach, validation, and run.
 *
 * <p>Registry: strong administrative retention of every created wrapper until
 * it is swept after death. Retention here is explicitly {@code NON-semantic}:
 * the pass iterates the registry to find candidates but never treats
 * registry membership as liveness. The registry is power-of-2 striped
 * (16 intrusive doubly-linked lists keyed by thread id): insertion appends
 * in $O(1)$ under only the owning stripe's monitor, and death sweeps
 * (pass or explicit finalize) splice out in $O(1)$ under that same stripe
 * monitor, so surviving weaks are never scanned or shifted. Growth past
 * {@code max(256, 2 * live size after the last pass)} records a pending
 * pass and bounces with {@link Abi#YIELD} while preserving the frozen
 * completed-operation {@code ResumePoint} in {@code f.next} (M1: never
 * replaced with {@code topInfo}; never a silent {@code RETURN} while
 * pending, even with an empty stack). Pass materialization/service stays
 * coordinator-owned. The hard cap ({@link #HARD_CAP}) refuses loudly only
 * after a failed pass; the exit-code mapping stays coordinator-owned.
 * Explicit finalization unlinks immediately in $O(1)$, so repeated
 * allocate/finalize cycles never grow the registry or arm passes by
 * themselves.
 *
 * <p>Lock order: stripe monitors, the pass-bookkeeping monitor, and instance
 * monitors are NEVER nested (always sequential), so the pass and mutators
 * cannot deadlock (See Note [Weak lock order and deadlock diagnosis]).
 * Live reads additionally refuse the impossible null-value shape instead of
 * publishing a bare null, and explicit finalization refuses the dead
 * sentinel as an action before claiming (See Note [Weak live-read and
 * delivery shape guards]).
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

  /**
   * Note [Weak monitor-held claim store]
   *
   * <p>Every {@code LIVE -> DEAD} transition in this file ({@link
   * #finalizeExplicit}, {@link #claimDead}, {@link #claimPassDeath}) executes
   * under the instance monitor with a same-monitor {@code LIVE} pre-check, and
   * no lock-free transition exists anywhere (the pass filters in {@link
   * WeakTrace} only read). Mutual exclusion therefore already decides the
   * single winner: when the pre-check observes {@code LIVE}, no other thread
   * can interleave a transition before our store, so the store never needs
   * the atomicity of a compare-and-set. Each site publishes with {@link
   * VarHandle#setRelease}: the release pairs with the {@link #stateAcquire}
   * acquire reads (including the lock-free pass filters) and with the
   * monitor-exit edge the monitor readers already rely on, so visibility is
   * identical to the old compare-and-set while the hardware fence drops from
   * a locked read-modify-write to a release store.
   *
   * <p>OBLIGATION on future edits: any new {@code LIVE -> DEAD} transition
   * must hold the instance monitor with a same-monitor {@code LIVE}
   * pre-check, and no transition may run lock-free; otherwise the store must
   * revert to a compare-and-set.
   */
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

  /** Number of intrusive-registry stripes (power of 2). */
  static final int NSTRIPES = 16;
  /** Stripe mask for thread-id striping. */
  static final int STRIPE_MASK = NSTRIPES - 1;

  /**
   * Striped intrusive registry: strong administrative retention, {@code
   * NON-semantic} storage. Each stripe owns one monitor plus a dummy
   * sentinel whose {@code prev}/{@code next} chain the live wrappers of
   * that stripe. Insertion appends in $O(1)$ under only the owning stripe's
   * monitor; sweeps splice out in $O(1)$ under the dead wrapper's stripe
   * monitor. Stripe monitors are never nested with each other or with
   * instance monitors (always sequential).
   */
  private static final Object[] STRIPE_LOCKS = new Object[NSTRIPES];
  private static final Weak[] STRIPE_HEADS = new Weak[NSTRIPES];
  /**
   * Fast global live count: incremented once per insert, decremented once
   * per unlink. Drives the trigger and the hard cap without scanning.
   */
  private static final AtomicInteger totalLiveCount = new AtomicInteger(0);
  /**
   * Registry epoch, bumped by {@link #resetForTest}. An unlink splices only
   * when the wrapper's {@link #linkEpoch} matches, so a stale shell from
   * before a reset can never splice (or double-count) the fresh registry.
   */
  private static volatile int registryEpoch;

  static {
    for (int i = 0; i < NSTRIPES; i++) {
      STRIPE_LOCKS[i] = new Object();
      STRIPE_HEADS[i] = new Weak(null, null, null, i, 0);
      STRIPE_HEADS[i].prev = STRIPE_HEADS[i];
      STRIPE_HEADS[i].next = STRIPE_HEADS[i];
    }
  }

  /**
   * Pass-bookkeeping monitor: serializes the trigger decision and the
   * {@link #sizeAfterLastPass} update when the registry is over threshold.
   * Never nested with stripe or instance monitors (always sequential).
   */
  private static final Object PASS_LOCK = new Object();
  /**
   * Live registry size after the last completed pass. Written under {@link
   * #PASS_LOCK} by {@link #notePass}; read lock-free by the {@link
   * #bounceIfTriggered} fast path below (a volatile read: always a recent
   * completed-pass baseline, which can only make the trigger decision
   * conservatively stale by one pass, rechecked under the monitor before
   * any bounce).
   */
  private static volatile int sizeAfterLastPass;
  /** A pass is owed. Set by mutators, cleared by the pass. */
  private static volatile boolean pendingPass;
  /** The last pass aborted. Arms the hard-cap refusal. */
  private static volatile boolean lastPassFailed;

  /**
   * Owning stripe of the current thread. Under a single capability every
   * stripe hashes to zero, so skip the {@code threadId} hash: the stripe
   * is fixed at construction ({@link #stripe}) and {@code unlink} uses the
   * stored stripe, so insert and unlink stay on stripe zero together.
   */
  private static int stripeForCurrentThread() {
    if (RtsSwitchPoints.isSingleCapability()) {
      return 0;
    }
    return ((int) Thread.currentThread().threadId()) & STRIPE_MASK;
  }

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
  /**
   * Newest-first C finalizers. Guarded by this instance monitor. Lazily
   * allocated on the first {@link #addC}: pure Haskell weaks and {@code
   * mkWeakNoFinalizer#} / {@code PlainForeignPtr} allocations never pay for
   * an {@code ArrayDeque} plus its {@code Object[16]} table.
   *
   * <p>W29AN: the lone finalizer lives in {@link #singleC} with no deque at
   * all (the foreignptr-finalize round shape: one {@code mkNoFinalizer} plus
   * one {@code addC} plus one explicit finalize). A second attach spills the
   * older scalar into a fresh deque behind the new head, preserving
   * newest-first order. Exactly one of the two representations holds state:
   * {@code singleC != null} implies {@code cFinalizers == null} and vice
   * versa. All readers below hold the instance monitor.
   */
  private ArrayDeque<CFinalizer> cFinalizers;
  /** W29AN: lone attached C finalizer (null when the deque owns the set). */
  private CFinalizer singleC;
  /**
   * Intrusive registry links. Guarded by {@code STRIPE_LOCKS[stripe]};
   * {@code null} when unlinked. Written only under the stripe monitor at
   * insert/unlink, never under the instance monitor.
   */
  private Weak prev;
  private Weak next;
  /** Owning registry stripe (fixed at construction from the creating thread). */
  final int stripe;
  /** Registry epoch at insert; unlinks only match the current epoch. */
  private int linkEpoch;

  /** One attached C finalizer: function plus its frozen operands. */
  public static final class CFinalizer {
    public final Addr fp;
    public final Addr ptr;
    public final long flag;
    public final Addr env;
    /**
     * Registered-adjustor snapshot when {@code fp} is a live Haskell
     * {@code wrapper} (see Note [C finalizer Haskell wrapper prohibition]
     * in {@code MallocOps}), else null. Administrative retention only: the
     * snapshot keeps that registration reachable until this finalizer is
     * dropped at its claim; it is never a semantic root and no stable pin
     * is taken or leaked. The entry identity stays encapsulated in the
     * snapshot, so this field is private with package-private accessors.
     */
    private final MallocOps.WrapperCFinalizer wrapper;

    CFinalizer(Addr fp, Addr ptr, long flag, Addr env) {
      this(fp, ptr, flag, env, null);
    }

    CFinalizer(Addr fp, Addr ptr, long flag, Addr env, MallocOps.WrapperCFinalizer wrapper) {
      this.fp = fp;
      this.ptr = ptr;
      this.flag = flag;
      this.env = env;
      this.wrapper = wrapper;
    }

    boolean hasWrapper() {
      return wrapper != null;
    }

    MallocOps.WrapperCFinalizer wrapper() {
      return wrapper;
    }
  }

  private Weak(Object key, Object value, Object action, int stripe, int epoch) {
    this.key = key;
    this.value = value;
    this.action = action;
    this.stripe = stripe & STRIPE_MASK;
    this.linkEpoch = epoch;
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
   * B3 bundled value/action view for the pass ({@link
   * WeakTrace#activateWeaksAgainst}): after the caller establishes key
   * liveness through {@link #key}, one monitor take returns {@code [key,
   * value, action]} instead of the three separate {@link #value}/{@link
   * #action} takes plus the {@link #hasAnyFinalizer} pre-read.
   * Outcome-identical: the caller traces the value while the key is live and
   * traces the action exactly when non-null (a null action is skipped either
   * way; attached C finalizers never ride the value trace). Same
   * take-by-take linearization as the old sequence; the pass runs with the
   * world stopped, so no interleaving exists either way.
   */
  static Object[] activationView(Weak w) {
    synchronized (w) {
      return new Object[] {w.key, w.value, w.action};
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
      return (cFinalizers == null ? 0 : cFinalizers.size()) + (singleC == null ? 0 : 1);
    }
  }

  /**
   * Fast finalizer presence: whether this weak carries a Haskell action or
   * any attached C finalizer. Lets the pass skip the action read (and lets
   * callers skip delivery-record finalizer allocation) for pure
   * no-finalizer weaks. Reads under the instance monitor.
   */
  boolean hasAnyFinalizer() {
    synchronized (this) {
      return action != null || cFinalizers != null || singleC != null;
    }
  }

  /** Owning registry stripe (test observable). */
  int stripeIndex() {
    return stripe;
  }

  /** Number of registry stripes (test observable). */
  static int stripeCount() {
    return NSTRIPES;
  }

  /** Newest-first copy of the attached C finalizers (test observable). */
  static List<CFinalizer> peekCFinalizers(Weak w) {
    synchronized (w) {
      if (w.cFinalizers != null) {
        return new ArrayList<>(w.cFinalizers);
      }
      return w.singleC == null ? new ArrayList<>() : new ArrayList<>(List.of(w.singleC));
    }
  }

  /**
   * Note [Weak heap layout for ghc-heap inspection]
   *
   * <p>Pinned native {@code StgWeak} layout (64-bit nonprofiling):
   * header, then pointer fields {@code cfinalizers, key, value,
   * finalizer, link}. ghc-heap's {@code getClosureData} decodes exactly
   * that order into {@code WeakClosure} while the weak is live; after
   * the single death claim the native info table is overwritten and the
   * same words decode as a constructor closure ({@code heap_weak}
   * expects {@code ConstrClosure} for the dead weak). This seam exposes
   * the five pointer args in pinned order: the first four fields under
   * the instance monitor, the link sequentially after it (stripe and
   * instance monitors are never nested; see Note [Weak heap link
   * enumeration] on {@link #heapLink}). {@code cfinalizers} is the newest
   * attached C finalizer's function address (the head of the native
   * CFinalizer list), or {@code null} when none is attached; {@code link}
   * is the previous live registry weak (the native {@code StgWeak_link},
   * set at creation to the previous capability-list head), or {@code null}
   * for the oldest live weak. A claimed-dead weak has already nulled
   * its triple and finalizers at the winner's safe point, so every
   * payload slot reads {@code null} here — the dead-graph-clearing
   * invariant, observable for heap inspection instead of pinning the
   * dead key/value through the wrapper. Administrative read only:
   * never a semantic root, never entered, no state change.
   *
   * @param w the weak to inspect; null refuses with {@code NullPointerException}
   * @return a fresh five-element array in pinned field order
   */
  static Object[] heapPtrArgs(Weak w) {
    if (w == null) {
      throw new NullPointerException("Weak.heapPtrArgs");
    }
    Object cfinHead;
    Object key;
    Object value;
    Object action;
    synchronized (w) {
      cfinHead = null;
      if (w.singleC != null) {
        cfinHead = w.singleC.fp;
      } else if (w.cFinalizers != null && !w.cFinalizers.isEmpty()) {
        cfinHead = w.cFinalizers.peekFirst().fp;
      }
      key = w.key;
      value = w.value;
      action = w.action;
    }
    return new Object[] {cfinHead, key, value, action, heapLink(w)};
  }

  /**
   * Note [Weak heap link enumeration]
   *
   * <p>Native {@code stg_mkWeakzh} sets {@code StgWeak_link(w)} to the
   * previous head of the creating capability's {@code weak_ptr_list} and
   * then prepends {@code w}, so a live weak's link is the next older weak
   * on that list ({@code NULL} only for the first weak ever created
   * there). The GC splices dead weaks out of the list, re-pointing each
   * survivor's link at the next older survivor. ghc-heap's
   * {@code collect_pointers} publishes the link word only when non-null,
   * which is how a traversal such as T21622's {@code collectWeaks}
   * observes the chain length.
   *
   * <p>The JVM registry appends at its stripe tail instead of
   * prepending, so the same older neighbour is {@code prev} in the
   * intrusive doubly-linked list, and the sentinel head terminates the
   * walk. This read holds only the owning stripe monitor (never nested
   * with an instance monitor, preserving the lock order above), refuses
   * stale-epoch shells, and walks past predecessors that are already
   * claimed dead but not yet spliced out — the exact node the spliced
   * list will expose once their unlink lands under this same monitor.
   * The result is the predecessor wrapper object only: administrative
   * heap-inspection storage, never a semantic root, and its key/value/
   * action fields stay exactly as non-roots as {@link #heapPtrArgs}
   * leaves them. No node is synthesized: when no live predecessor was
   * actually registered on this stripe, the result is {@code null} and
   * the caller publishes the trimmed four-pointer shape.
   *
   * @param w the weak to inspect; null refuses with {@code NullPointerException}
   * @return the previous live registry weak, or {@code null} when none exists
   */
  static Weak heapLink(Weak w) {
    if (w == null) {
      throw new NullPointerException("Weak.heapLink");
    }
    synchronized (STRIPE_LOCKS[w.stripe]) {
      if (w.linkEpoch != registryEpoch) {
        return null;
      }
      Weak head = STRIPE_HEADS[w.stripe];
      Weak p = w.prev;
      while (p != null && p != head
          && (p.linkEpoch != registryEpoch || p.stateAcquire() != LIVE)) {
        p = p.prev;
      }
      return (p == null || p == head) ? null : p;
    }
  }

  /** Heap-inspection liveness: true exactly when the death claim won. */
  static boolean heapDead(Weak w) {
    if (w == null) {
      throw new NullPointerException("Weak.heapDead");
    }
    return w.stateAcquire() == DEAD;
  }

  /**
   * M2 creation gate: recognized guest heap objects (pointer shapes) for
   * {@code mkWeak#} keys and values. Instanceof only, never forcing (no enter,
   * no payload read, no state change). Anything else (plain {@code Object},
   * JDK values, descriptors, administrative handles) faults before insertion.
   */
  static boolean isHeapValue(Object o) {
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
        || o instanceof ThreadId
        // W270: unlifted guest heap values the pass already traces as
        // roots (PromptTag# prompt tags, StablePtr/StableName cells) are
        // legal mkWeak# keys/values natively; rejecting them faulted
        // closed spuriously while WeakTrace accepted them. Same
        // no-force instanceof discipline as every lane above.
        || o instanceof PromptTag
        || o instanceof StableTable.StablePtr
        || o instanceof StableTable.StableName
        // W277: a bare FUNCTION Info is a legal function value (formal-0
        // entries are entered, never Pap-wrapped; Apply.applyVoid enters
        // them directly), so it is a legal unlifted key/value shape. The
        // pass traces Info leaves natively; null-code descriptors refuse.
        || o instanceof Info info && info.kind == Abi.FUNCTION && info.code != null;
  }

  /**
   * M2 creation gate: callable finalizer actions for {@code mkWeak#}.
   * {@link Thunk} (suspended IO, enterable), {@link Pap} (partial application),
   * {@link ApStack} (suspended computation), and bare FUNCTION {@link Info}
   * function values are callable (non-{@code Pap} shapes are stored through
   * {@link #closureAction}). R3-R2: {@link
   * Con} is rejected, aligned with {@link Apply#applyVoid} which faults on a
   * non-function value (a delivered finalizer is void-applied, never a bare
   * data value). Instanceof only, never forcing. Data values, cells, handles,
   * descriptors, and JDK values fault before insertion.
   */
  private static boolean isCallableAction(Object o) {
    return o instanceof Thunk
        || o instanceof Pap
        || o instanceof ApStack
        // W277: bare FUNCTION Info actions (entered directly by
        // Apply.applyVoid) are callable; null-code descriptors are not.
        || o instanceof Info info && info.kind == Abi.FUNCTION && info.code != null;
  }

  /**
   * Note [Weak finalizer Closure normalization]
   *
   * <p>Generated code consumes a delivered finalizer action through the
   * {@link Closure} fast-apply surface ({@code Pap} is its sole
   * implementor), while Haskell suspended actions normally arrive as
   * {@link Thunk} (or {@link ApStack} / bare FUNCTION {@link Info}).
   * Publishing those verbatim made the consumer's cast to {@code Closure}
   * throw {@link ClassCastException} (w277 Pixel failure). Every admitted
   * non-{@code Pap} action is therefore stored wrapped in one shared shim
   * {@code Pap} whose function enters the captured action through
   * {@link Apply#applyVoid} — the exact protocol the scheduler finalizer
   * boot already applies — so the explicit ({@link #finalizeExplicit}) and
   * pass ({@link WeakTrace.Death}) deliveries always publish a {@code
   * Closure}, the pass still traces the captured action through the shim's
   * capture edge, and {@code Pap} actions ride through identical (the
   * ForeignPtr drain shape). The wrapper allocates once at creation and
   * adds no enter, no forcing, and no new flag.
   */
  private static final class ActionShimCode extends Code {
    private ActionShimCode() {}

    @Override
    public int run(int label, Fiber f) {
      if (label != 0) {
        return f.fault("weak finalizer action shim label " + label);
      }
      Object action = f.takeR(0);
      return Apply.applyVoid(f, action);
    }

    @Override
    public Info info(int label) {
      return ACTION_SHIM_FUN;
    }
  }

  private static final ActionShimCode ACTION_SHIM_CODE = new ActionShimCode();
  private static final Info ACTION_SHIM_FUN =
      Info.blockWithFormal(
          ACTION_SHIM_CODE, 0, Abi.FUNCTION, "<weak-finalizer-action>", 0, 1, 1, 0, 0);
  private static final Info ACTION_SHIM_PAP = Pap.descriptor("<weak-finalizer-action>");
  private static final byte[] ACTION_SHIM_REPS = {Abi.REP_REF};

  /** Normalize an admitted action to the {@link Closure} funnel (see Note above). */
  static Object closureAction(Object action) {
    if (action == null || action instanceof Pap) {
      return action;
    }
    return Pap.ofR1(ACTION_SHIM_PAP, ACTION_SHIM_FUN, action, ACTION_SHIM_REPS, 1);
  }

  /**
   * Cold fault arms for {@link #mk} / {@link #mkNoFinalizer} (W34AW): the
   * string-concat refusal diagnostics live here so the hot creation path
   * stays small enough for C2 to inline. Behavior-identical: same fault
   * strings, same fail-closed order (nulls, then key, then value, then
   * action).
   */
  private static int faultMkNull(Fiber f) {
    return f.fault("REFUSED: mkWeak# needs a non-null key, value, and finalizer action");
  }

  private static int faultMkKey(Fiber f, Object key) {
    return f.fault("REFUSED: mkWeak# key must be a heap object, got "
        + key.getClass().getName());
  }

  private static int faultMkValue(Fiber f, Object value) {
    return f.fault("REFUSED: mkWeak# value must be a heap object, got "
        + value.getClass().getName());
  }

  private static int faultMkAction(Fiber f, Object action) {
    return f.fault("REFUSED: mkWeak# finalizer action must be callable"
        + " (Thunk/Pap/ApStack), got " + action.getClass().getName());
  }

  /**
   * Note [Weak live-read and delivery shape guards]
   *
   * <p>Two impossible-shape fail-closed arms. Construction ({@link #mk},
   * {@link #mkProven}, {@link #mkNoFinalizer}) requires non-null heap
   * key/value lanes and callable (never {@link #DUMMY}) actions, and the
   * single death winner nulls the triple only under the instance monitor at
   * its safe point while live readers hold that same monitor — so a LIVE
   * weak always carries a non-null value and a non-sentinel action. Both
   * arms below therefore never fire on production paths; they exist so a
   * future holder-lifecycle bug fails closed (a fiber fault, never a bare
   * {@code null} or a delivered dead sentinel) instead of publishing a
   * shape the coordinator cannot distinguish from a real miss. The action
   * arm runs before the winning claim, so a refusal leaves the weak LIVE.
   * Package-visible (never called on the hot path) so the RTS triad
   * exercises each arm directly as its failing-first seam.
   */
  static int faultLiveNullValue(Fiber f) {
    return f.fault("REFUSED: deRefWeak# live weak with null value");
  }

  static int faultDeadAction(Fiber f) {
    return f.fault("REFUSED: finalizeWeak# action is the dead sentinel");
  }

  private static int faultMkNoFinalizerNull(Fiber f) {
    return f.fault("REFUSED: mkWeakNoFinalizer# needs a non-null key and value");
  }

  private static int faultMkNoFinalizerKey(Fiber f, Object key) {
    return f.fault("REFUSED: mkWeakNoFinalizer# key must be a heap object, got "
        + key.getClass().getName());
  }

  private static int faultMkNoFinalizerValue(Fiber f, Object value) {
    return f.fault("REFUSED: mkWeakNoFinalizer# value must be a heap object, got "
        + value.getClass().getName());
  }

  /**
   * Cold hard-cap refusal shared by {@link #insert} and {@link
   * #insertSingleOwner} (B3 C2 {@code FreqInlineSize} audit): the string
   * concatenation lives out of line so both hot insert bodies keep their
   * inline budget. Behavior-identical: same fault, same {@code -1} refusal
   * after a failed pass. Package-visible (never called on the hot path) so
   * the RTS triad exercises the arm directly as its failing-first seam.
   */
  static void faultHardCap(Fiber f) {
    f.fault("REFUSED: weak registry hard cap " + HARD_CAP + " reached after a failed pass");
  }

  /**
   * Cold trigger-resume refusal arm for {@link #bounceIfTriggered} (B3): the
   * kind/name string-concat diagnostic lives out of line so the hot trigger
   * body stays small enough for C2 to inline. Behavior-identical: same fault
   * string, same fail-closed order. Package-visible (never called on the hot
   * path) so the RTS triad exercises the arm directly as its failing-first
   * seam.
   */
  static int faultTriggerResume(Fiber f) {
    return f.fault("REFUSED: weak trigger needs a ResumePoint in f.next"
        + " (got kind " + f.next.kind + " " + f.next.name + ")");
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
      return faultMkNull(f);
    }
    if (!isHeapValue(key)) {
      return faultMkKey(f, key);
    }
    if (!isHeapValue(value)) {
      return faultMkValue(f, value);
    }
    if (!isCallableAction(action)) {
      return faultMkAction(f, action);
    }
    Weak w =
        new Weak(key, value, closureAction(action), stripeForCurrentThread(), registryEpoch);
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
   * Proven-shapes {@code mkWeak#} for callers that already established the
   * object-lane contract (non-null heap key/value, callable action), such as
   * {@link ForeignPtrOps#addConcFinalizer}, whose shape walk proves the key
   * (the cell {@link MutVar} itself, or a heap-typed non-cell field), checks
   * the value, and freshly builds the drain {@link Pap}.
   *
   * <p>Behavior is identical to {@link #mk} on every input the contract
   * admits: same construction, same insert, same trigger check, same
   * reachability fences, same register publication. Only the re-validation
   * is skipped (nulls still fault closed through the shared arms; any other
   * contract violation is a caller bug, exactly like passing a stale shape
   * to any other unchecked internal). New callers must prove the shapes at
   * their own walk or decline first; this entry never widens what the
   * registry accepts.
   */
  public static int mkProven(Fiber f, Object key, Object value, Object action) {
    if (f == null) {
      throw new NullPointerException("mkWeak# fiber");
    }
    if (key == null || value == null || action == null) {
      return faultMkNull(f);
    }
    Weak w =
        new Weak(key, value, closureAction(action), stripeForCurrentThread(), registryEpoch);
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
      return faultMkNoFinalizerNull(f);
    }
    if (!isHeapValue(key)) {
      return faultMkNoFinalizerKey(f, key);
    }
    if (!isHeapValue(value)) {
      return faultMkNoFinalizerValue(f, value);
    }
    Weak w = new Weak(key, value, null, stripeForCurrentThread(), registryEpoch);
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
   * Note [Weak single-owner registry lane]
   *
   * <p>When the calling thread is the registered single-carrier capability
   * thread ({@link RtsSwitchPoints#isSingleCarrierCapability}) and the
   * wrapper lives on stripe zero, the stripe monitor is redundant: the
   * carrier is then the sole registry mutator, exactly the widening
   * discipline the {@code Thunk} single-carrier lane, the {@code MVar}
   * blind stores, and the {@code TVar}/{@code StmTxn} flat commits already
   * rely on (see Note [Single-Carrier Identity for Non-CAS MVar/STM Fast
   * Paths] in {@link RtsSwitchPoints}). Invalidation (second capability,
   * foreign callback) runs at a global safepoint before any second mutator
   * starts, so no thread can observe the unlocked link stores afterwards;
   * the pass itself runs on this same thread at a BLOCK boundary with the
   * mutator parked, and every other registry reader ({@link
   * #snapshotRegistry}, {@link #resetForTest}, {@link #sweepDead}) keeps its
   * stripe locks, which still exclude the multi-capability mutators. The
   * global live count stays an {@link java.util.concurrent.atomic.AtomicInteger}
   * on both lanes (exact hard-cap accounting is never weakened), the epoch
   * stamp/check keeps its volatile protocol, and the splice/append order is
   * unchanged. Stripe-nonzero wrappers (built under a past multi-capability
   * era) and non-carrier threads always take the locked lane, so a stale
   * carrier registration can only fail closed toward the monitor, never
   * open an unlocked splice.
   *
   * <p>Outside the contract — concurrent direct registry mutation from a
   * non-carrier thread while the carrier fast-paths — behaves like the
   * analogous out-of-contract MVar/STM access: unsupported. Production
   * cannot reach it (the invalidation protocol precedes any second
   * mutator); tests stay sequential around {@link #resetForTest} as that
   * method already requires.
   */
  private static boolean singleOwnerLane(Weak w) {
    return w.stripe == 0 && RtsSwitchPoints.isSingleCarrierCapability();
  }

  /**
   * Insert in $O(1)$ under only the owning stripe's monitor: append at the
   * stripe tail, stamp the epoch, and bump the global live count. Returns
   * the post-insert live count, or -1 after recording a fault (hard cap
   * reached after a failed pass). See Note [Weak single-owner registry lane]:
   * the single-owner lane skips only the redundant stripe monitor.
   */
  private static int insert(Weak w, Fiber f) {
    if (singleOwnerLane(w)) {
      return insertSingleOwner(w, f);
    }
    synchronized (STRIPE_LOCKS[w.stripe]) {
      // W34AW: test the failed-pass flag first. It is false on every hot
      // path, so the short-circuit skips the AtomicInteger volatile read per
      // insert. Equivalent refusal: the conjunction is still observed under
      // the stripe monitor, refusing exactly when the cap is reached after a
      // failed pass.
      if (lastPassFailed && totalLiveCount.get() >= HARD_CAP) {
        faultHardCap(f);
        return -1;
      }
      Weak head = STRIPE_HEADS[w.stripe];
      w.prev = head.prev;
      w.next = head;
      head.prev.next = w;
      head.prev = w;
      w.linkEpoch = registryEpoch;
      return totalLiveCount.incrementAndGet();
    }
  }

  /**
   * Single-owner insert (see Note [Weak single-owner registry lane]): the
   * same append, epoch stamp, and exact count bump as {@link #insert},
   * without the redundant stripe monitor. Same refusal, same order.
   */
  private static int insertSingleOwner(Weak w, Fiber f) {
    if (lastPassFailed && totalLiveCount.get() >= HARD_CAP) {
      faultHardCap(f);
      return -1;
    }
    Weak head = STRIPE_HEADS[0];
    w.prev = head.prev;
    w.next = head;
    head.prev.next = w;
    head.prev = w;
    w.linkEpoch = registryEpoch;
    return totalLiveCount.incrementAndGet();
  }

  /**
   * $O(1)$ intrusive unlink under the wrapper's own stripe monitor.
   * Sequential with — never nested in — instance monitors. Idempotent: an
   * already-unlinked or stale (pre-reset epoch) shell only has its links
   * cleared and never moves the live count. The single-owner lane (see Note
   * [Weak single-owner registry lane]) skips only the redundant stripe
   * monitor.
   */
  private static void unlink(Weak w) {
    if (singleOwnerLane(w)) {
      unlinkSingleOwner(w);
      return;
    }
    synchronized (STRIPE_LOCKS[w.stripe]) {
      if (w.prev == null || w.next == null || w.linkEpoch != registryEpoch) {
        w.prev = null;
        w.next = null;
        return;
      }
      w.prev.next = w.next;
      w.next.prev = w.prev;
      w.prev = null;
      w.next = null;
      totalLiveCount.decrementAndGet();
    }
  }

  /**
   * Single-owner unlink (see Note [Weak single-owner registry lane]): the
   * same epoch-guarded idempotent splice and exact count decrement as {@link
   * #unlink}, without the redundant stripe monitor.
   */
  private static void unlinkSingleOwner(Weak w) {
    if (w.prev == null || w.next == null || w.linkEpoch != registryEpoch) {
      w.prev = null;
      w.next = null;
      return;
    }
    w.prev.next = w.next;
    w.next.prev = w.prev;
    w.prev = null;
    w.next = null;
    totalLiveCount.decrementAndGet();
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
    // W34Y: the common far-below-threshold case (every ForeignPtr
    // allocation) answers before the system-property read below: with
    // size <= TRIGGER_MIN both old-code conditions hold for either flag
    // value (fastThreshold >= minTrigger >= TRIGGER_MIN >= size and
    // size <= HARD_CAP), so this early RETURN is behavior-identical and
    // skips one getBoolean per insert on the hot path.
    if (size <= TRIGGER_MIN && size <= HARD_CAP) {
      return Abi.RETURN;
    }
    int minTrigger = Boolean.getBoolean("ghcjvm.allowUserFfi") ? 8192 : TRIGGER_MIN;
    // W34V: lock-free fast path for the common far-below-threshold case
    // (every ForeignPtr allocation pays this): one volatile baseline read
    // and no monitor enter. Only an over-threshold size takes PASS_LOCK and
    // rechecks the baseline there before recording the pending pass, so the
    // trigger boundary (size T returns, T+1 yields) and the hard-cap refusal
    // arm exactly what the locked check would decide.
    int fastThreshold = Math.max(minTrigger, sizeAfterLastPass * 2);
    if (size <= fastThreshold && size <= HARD_CAP) {
      return Abi.RETURN;
    }
    synchronized (PASS_LOCK) {
      int threshold = Math.max(minTrigger, sizeAfterLastPass * 2);
      if (size <= threshold && size <= HARD_CAP) {
        return Abi.RETURN;
      }
      pendingPass = true;
    }
    if (Dispatcher.hasResumeNext(f.next)) {
      return Abi.YIELD;
    }
    // Note [Weak trigger plain-next materialization]
    // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    // A plain (non-resume) f.next is not resume currency, but it is also
    // not a contract violation worth faulting the mutator over: the
    // ForeignPtr pressure shape (weak001: addConcFinalizer -> mkProven
    // per mallocBytes iteration) reaches this bounce from primop
    // lowerings that never installed a ResumePoint, with the caller's
    // return frame still on the Haskell stack. Faulting there killed
    // the run at the 257th weak instead of servicing the owed pass.
    // Materialize the resume from the stack top exactly like the
    // null-next lane always has (peek, never pop: the return frame
    // stays on the stack for the resumed continuation), and keep the
    // fail-closed fault only when neither a resume descriptor nor a
    // stack frame exists to resume from.
    if (f.stackDepthRefs() == 0) {
      if (f.next != null) {
        return faultTriggerResume(f);
      }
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

  /** Cold refusal arm for {@link #addC} (B3): the fail-closed diagnostic lives out of line
   * so the hot body stays small enough for C2 to inline. */
  private static int faultAddCWeak(Fiber f) {
    return f.fault("REFUSED: addCFinalizerToWeak# on a non-Weak value");
  }

  /** Cold refusal arm for {@link #addC} (B3): the fail-closed diagnostic lives out of line
   * so the hot body stays small enough for C2 to inline. */
  private static int faultAddCFn(Fiber f) {
    return f.fault("REFUSED: addCFinalizerToWeak# function is not an Addr");
  }

  /** Cold refusal arm for {@link #addC} (B3): the fail-closed diagnostic lives out of line
   * so the hot body stays small enough for C2 to inline. */
  private static int faultAddCPtr(Fiber f) {
    return f.fault("REFUSED: addCFinalizerToWeak# data pointer is not an Addr");
  }

  /** Cold refusal arm for {@link #addC} (B3): the fail-closed diagnostic lives out of line
   * so the hot body stays small enough for C2 to inline. */
  private static int faultAddCEnv(Fiber f) {
    return f.fault("REFUSED: addCFinalizerToWeak# env pointer is not an Addr");
  }

  /** Cold refusal arm for {@link #addC} (B3): the fail-closed diagnostic lives out of line
   * so the hot body stays small enough for C2 to inline. */
  private static int faultAddCUnknown(Fiber f) {
    return f.fault("REFUSED: addCFinalizerToWeak# unknown function address"
        + " (only the no-libdw finalizers and pinned &free)");
  }

  /** Cold refusal arm for {@link #addC} (B3): the fail-closed diagnostic lives out of line
   * so the hot body stays small enough for C2 to inline. */
  private static int faultAddCFlag(Fiber f) {
    return f.fault("REFUSED: addCFinalizerToWeak# nonzero flag needs a two-pointer"
        + " call (no general FFI)");
  }

  /** Cold refusal arm for {@link #addC}: a live registered wrapper whose descriptor
   * is not exactly {@code vp}/{@code vpp} (void return included) is refused at
   * attach, preserving the signature refusal (see Note [C finalizer Haskell
   * wrapper prohibition] in {@code MallocOps}). */
  private static int faultAddCWrapperSignature(Fiber f) {
    return f.fault("REFUSED: addCFinalizerToWeak# Haskell wrapper FunPtr signature"
        + " is incompatible with a C finalizer call");
  }

  /** Cold refusal arm for {@link #addC}: the wrapper registration was released
   * between classification and the attach recheck under the instance
   * monitor (its {@code freeHaskellFunPtr} linearized first). */
  private static int faultAddCWrapperStale(Fiber f) {
    return f.fault("REFUSED: addCFinalizerToWeak# Haskell wrapper FunPtr is stale"
        + " (released before registration)");
  }

  /**
   * Cold attach staging for {@link #addC} (B3): the newest-first prepend plus
   * the lone-scalar spill, out of line so the hot claim body stays small
   * enough for C2 to inline. Call only with the instance monitor held (same
   * discipline as {@link #stageGeneralDueLocked}): construction plus list
   * surgery with no interleaving attach. Behavior-identical newest-first
   * order on every shape.
   */
  private static void attachLocked(
      Weak w, Addr fn, Addr parg, long flag, Addr earg, MallocOps.WrapperCFinalizer wrapper) {
    // W29AN: a lone finalizer stays scalar (no deque, no table); the
    // second attach spills the older scalar behind the new head, keeping
    // newest-first order.
    CFinalizer c = new CFinalizer(fn, parg, flag, earg, wrapper);
    if (w.cFinalizers != null) {
      w.cFinalizers.addFirst(c);
    } else if (w.singleC != null) {
      ArrayDeque<CFinalizer> dq = new ArrayDeque<>();
      dq.addFirst(c);
      dq.addLast(w.singleC);
      w.singleC = null;
      w.cFinalizers = dq;
    } else {
      w.singleC = c;
    }
  }

  /**
   * {@code addCFinalizerToWeak#}: serialize against the death claim. Dead
   * reports {@code w[0]=0} without prepending; live prepends newest-first and
   * reports {@code w[0]=1}. The two no-libdw one-pointer finalizers with
   * flag 0, the pinned {@code &free} forms, allowUserFfi native forms, and
   * live registered Haskell wrappers with a C-finalizer-compatible
   * signature are admitted; everything else fails closed. Success paths
   * clear stale {@code r[]} lanes (M1 owner duty); pass service stays
   * coordinator-owned.
   */
  public static int addC(Fiber f, Object fp, Object ptr, long flag, Object env, Object weak) {
    if (f == null) {
      throw new NullPointerException("addCFinalizerToWeak# fiber");
    }
    if (!(weak instanceof Weak w)) {
      return faultAddCWeak(f);
    }
    if (!(fp instanceof Addr fn)) {
      return faultAddCFn(f);
    }
    if (!(ptr instanceof Addr parg)) {
      return faultAddCPtr(f);
    }
    if (!(env instanceof Addr earg)) {
      return faultAddCEnv(f);
    }
    // W34AD: test the pure field read first so PURE-address finalizers (every
    // no-libdw attach) skip the synchronized system-property lookup below.
    boolean userNativeCFin =
        fn.profile() == Addr.Profile.NATIVE && Boolean.getBoolean("ghcjvm.allowUserFfi");
    // Pinned &free: the &free label materializes unconditionally (no
    // allowUserFfi grant; Linker labelValue), so its finalizer form
    // (newForeignPtr free p, fptr02) is admitted at either flag; execution
    // routes through MallocOps.invokeCFinalizer's libc-free leg.
    boolean pinnedFree =
        !isPoolRelease(fn) && !isBacktraceFree(fn) && !userNativeCFin
            && MallocOps.isPinnedFreeAddress(fn);
    // Registered Haskell wrapper (ffi020): registration itself is lawful;
    // only actual finalization re-enters Haskell and is prohibited there
    // (see Note [C finalizer Haskell wrapper prohibition] in MallocOps).
    // A signature-incompatible live wrapper is refused here instead.
    // Weak234: a stamped-but-released wrapper also classifies here (owner-
    // local provenance survives map removal), so the stale recheck below
    // refuses it before the generic userNativeCFin leg can admit it.
    MallocOps.WrapperCFinalizer wrapperFin = MallocOps.wrapperCFinalizer(fn, flag);
    if (wrapperFin != null && !wrapperFin.signatureOk()) {
      return faultAddCWrapperSignature(f);
    }
    boolean wrapperOk = wrapperFin != null;
    if (!isPoolRelease(fn)
        && !isBacktraceFree(fn)
        && !pinnedFree
        && !userNativeCFin
        && !wrapperOk) {
      return faultAddCUnknown(f);
    }
    if (flag != 0 && !userNativeCFin && !pinnedFree && !wrapperOk) {
      return faultAddCFlag(f);
    }
    boolean wrapperStale = false;
    synchronized (w) {
      if (w.stateAcquire() == DEAD) {
        f.w[0] = 0;
        clearStaleRefs(f);
        return Abi.RETURN;
      }
      // Registration/release race: a freeHaskellFunPtr that linearized
      // after classification but before this attach wins; the entry
      // identity recheck under the instance monitor refuses the stale
      // snapshot instead of attaching a dead registration.
      if (wrapperOk && !wrapperFin.isLiveFor(fn)) {
        wrapperStale = true;
      } else {
        attachLocked(w, fn, parg, flag, earg, wrapperOk ? wrapperFin : null);
      }
    }
    if (wrapperStale) {
      return faultAddCWrapperStale(f);
    }
    f.w[0] = 1;
    clearStaleRefs(f);
    return bounceIfTriggered(f, totalLiveCount.get());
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
      // See Note [Weak live-read and delivery shape guards]: a LIVE weak
      // always carries a value; refuse instead of publishing a bare null.
      if (w.value == null) {
        return faultLiveNullValue(f);
      }
      f.w[0] = 1;
      f.r[0] = w.value;
      return Abi.RETURN;
    }
  }

  /**
   * Cold general-path staging for {@link #finalizeExplicit} (W34AW): build
   * the due C-finalizer list and validate it, so the hot claim method stays
   * small enough for C2 to inline. Call only with the instance monitor held:
   * {@link #addC} mutates the same fields under that monitor, and D-099
   * requires validation before the winning claim with no interleaving attach.
   * Behavior-identical: newest-first order (lone deque element via {@code
   * List.of}, multi-element defensive {@code ArrayList} copy), then the exact
   * {@link #validateCFinalizers} refusal scan.
   */
  private static List<CFinalizer> stageGeneralDueLocked(Weak w) {
    ArrayDeque<CFinalizer> backing = w.cFinalizers;
    CFinalizer single = w.singleC;
    List<CFinalizer> due = (backing == null)
        ? List.of(single)
        : (backing.size() == 1) ? List.of(backing.peekFirst()) : new ArrayList<>(backing);
    // D-099: validate before the winning claim so a refusal leaves the
    // weak LIVE with its action intact instead of dropping it post-claim.
    validateCFinalizers(due);
    return due;
  }

  /**
   * Cold general-path runner for {@link #finalizeExplicit} (W34AW): the
   * contained newest-first C-finalizer loop, called after the Haskell action
   * is published. Behavior-identical: D-164 per-finalizer containment inside
   * {@link #runCFinalizers}, plus defense-in-depth containment here, so a
   * throwing finalizer drops neither the published action nor the sweep.
   */
  private static void runGeneralDueContained(List<CFinalizer> due) {
    try {
      runCFinalizers(due);
    } catch (RuntimeException ignored) {
      // D-164: defense in depth — per-finalizer containment inside
      // runCFinalizers already kept every remaining finalizer running
      // (pre-claim refusals still throw above via validateCFinalizers with
      // the weak left LIVE).
    }
  }

  private static int faultFinalizeNonWeak(Fiber f) {
    return f.fault("REFUSED: finalizeWeak# on a non-Weak value");
  }

  /**
   * Cold loser/dead publish for {@link #finalizeExplicit} (W34AW): the exact
   * {@code w[0]=0} plus {@link #DUMMY} miss report shared by the dead-entry
   * and lost-claim arms, kept out of the hot claim body for the C2 budget.
   */
  private static int deadWeakResult(Fiber f) {
    f.w[0] = 0;
    f.r[0] = DUMMY;
    return Abi.RETURN;
  }

  /**
   * Winner publish for {@link #finalizeExplicit} (W34AW): the exact {@code
   * w[0]=1} plus frozen Haskell action report, or {@code w[0]=0} plus {@link
   * #DUMMY} for an action-free weak. Small enough to inline back into the
   * hot path; kept separate only for the caller-side bytecode budget.
   */
  private static void publishFrozenAction(Fiber f, Object frozenAction) {
    if (frozenAction == null) {
      f.w[0] = 0;
      f.r[0] = DUMMY;
    } else {
      f.w[0] = 1;
      f.r[0] = frozenAction;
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
      return faultFinalizeNonWeak(f);
    }
    List<CFinalizer> due = null;
    Object frozenAction;
    CFinalizer fastSingle = null;
    boolean fastNone = false;
    synchronized (w) {
      if (w.stateAcquire() != LIVE) {
        return deadWeakResult(f);
      }
      // See Note [Weak live-read and delivery shape guards]: the dead
      // sentinel is never a callable action, so a sentinel action is a
      // corrupt holder. Refuse before the winning claim (the weak stays
      // LIVE) instead of delivering the miss sentinel as a live action.
      if (w.action == DUMMY) {
        return faultDeadAction(f);
      }
      // W29AH/W29AN/W29AV: lone/empty known-good shape skips the List copy
      // and the validation scan (a lone scalar finalizer with flag 0 and an
      // admitted no-libdw symbol passes validateCFinalizers by construction);
      // the narrow dispatch below runs it with no newest-first loop.
      // Multi-finalizer LIFO order keeps the defensive copy (staged cold).
      // Empty skips both.
      ArrayDeque<CFinalizer> backing = w.cFinalizers;
      CFinalizer single = w.singleC;
      if (backing == null && single == null) {
        fastNone = true;
      } else if (backing == null
          && single.flag == 0
          && (isPoolRelease(single.fp) || isBacktraceFree(single.fp))) {
        fastSingle = single;
      } else {
        due = stageGeneralDueLocked(w);
      }
      // See Note [Weak monitor-held claim store]: the same-monitor LIVE
      // pre-check above already decided the winner, so publish with a release
      // store instead of a redundant compare-and-set.
      STATE.setRelease(w, DEAD);
      frozenAction = w.action;
      w.cFinalizers = null;
      w.singleC = null;
      w.key = null;
      w.value = null;
      w.action = null;
    }
    // D-164: publish the Haskell action BEFORE the C downcalls below, so a
    // throwing finalizer can never drop it; per-finalizer containment lives
    // inside runCFinalizers and the sweep still runs afterwards.
    // Cf. Scheduler's finalizer-swallow: a dead weak's action never kills
    // its neighbors.
    publishFrozenAction(f, frozenAction);
    // Wave 29AV: the lone known-good finalizer claimed above runs through
    // the narrow dispatcher with no List, no validation scan, and no
    // newest-first loop; every other shape keeps the exact general path.
    if (fastSingle != null) {
      runOneKnownCFinalizer(fastSingle);
    } else if (!fastNone) {
      runGeneralDueContained(due);
    }
    sweepOne(w);
    return Abi.RETURN;
  }

  /**
   * Wave 29AV narrow dispatch for the lone known-good C finalizer claimed by
   * {@link #finalizeExplicit}: flag 0 with an admitted no-libdw symbol (PURE
   * profile, established under the instance monitor before the winning
   * claim; the frozen holder cannot change afterwards). Runs exactly the
   * callee {@link #runCFinalizers} would select for this shape, with the same
   * per-finalizer containment: a throwing downcall drops neither the already
   * published Haskell action nor the registry sweep, which both happen
   * outside this call exactly as on the general path.
   */
  private static void runOneKnownCFinalizer(CFinalizer c) {
    try {
      if (isPoolRelease(c.fp)) {
        LibdwDisabled.callPoolRelease(c.fp, c.ptr);
      } else {
        LibdwDisabled.callBacktraceFree(c.fp, c.ptr);
      }
    } catch (RuntimeException swallowed) {
      // D-164: contained, like each per-finalizer arm of runCFinalizers.
    }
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
   *
   * <p>Release schedule: validation ({@link #validateCFinalizers}) and
   * dispatch are separate checks. A wrapper released between them passes
   * validation, then refuses here at the {@code isLiveFor} recheck; that
   * refusal is contained per-finalizer, so remaining finalizers still run.
   * On the claim paths the weak is already {@code DEAD} by dispatch, so this
   * refusal is internal only: it neither surfaces nor leaves the weak
   * {@code LIVE} (unlike a pre-claim validation refusal). A live wrapper
   * still takes the fatal arm below, and registration-id identity keeps a
   * reused raw address (ABA) from reviving a stale snapshot.
   */
  /*
   * See Note [B3 Gc Memory Inline Budget]: shared cold nonzero-flag
   * refusal for the death-delivery C-finalizer scan. Both the run and the
   * pre-claim validation scan delegate here, so the per-finalizer loop
   * carries zero invokedynamic string concatenation and the message is
   * built once. Behavior-identical: same exception, same text.
   */
  static IllegalStateException coldNonzeroFlag() {
    return new IllegalStateException("REFUSED: Weak C finalizer with nonzero flag"
        + " (no two-pointer call)");
  }

  static void runCFinalizers(List<CFinalizer> due) {
    for (CFinalizer c : due) {
      try {
        // Registered Haskell wrapper: actually finalizing it would call
        // back into Haskell from a C finalizer, which GHC prohibits.
        // Never invoke the stub; take the existing fatal path (exact
        // diagnostic, process status 1) instead. A registration released
        // since attach is stale and refuses without invocation. This arm
        // precedes the user-native leg so an adjustor stub is never
        // downcalled even under ghcjvm.allowUserFfi.
        if (c.hasWrapper()) {
          if (!c.wrapper().isLiveFor(c.fp)) {
            throw new IllegalStateException(
                "REFUSED: Weak C finalizer Haskell wrapper FunPtr is stale"
                    + " (released before finalization)");
          }
          String prog = Main.activeProgramName;
          MallocOps.fatalCFinalizerCalledBack(
              prog == null || prog.isEmpty() ? "ghc-jvm" : prog);
          continue;
        }
        // W34AD: pure field read first (see addC).
        if (c.fp.profile() == Addr.Profile.NATIVE
            && Boolean.getBoolean("ghcjvm.allowUserFfi")) {
          MallocOps.invokeCFinalizer(c.fp, c.ptr, c.flag, c.env);
          continue;
        }
        // Pinned &free (admitted at attach without the user-FFI grant):
        // run through the libc-free leg of invokeCFinalizer at either flag.
        if (MallocOps.isPinnedFreeAddress(c.fp)) {
          MallocOps.invokeCFinalizer(c.fp, c.ptr, c.flag, c.env);
          continue;
        }
        if (c.flag != 0) {
          throw coldNonzeroFlag();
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
      // Registered Haskell wrapper: admitted (the prohibition fires at
      // run time, never here), unless its registration was released
      // since attach -- a stale snapshot refuses pre-claim exactly like
      // any other invalid finalizer, leaving the weak LIVE.
      if (c.hasWrapper()) {
        if (!c.wrapper().isLiveFor(c.fp)) {
          throw new IllegalStateException(
              "REFUSED: Weak C finalizer Haskell wrapper FunPtr is stale"
                  + " (released before finalization)");
        }
        continue;
      }
      // W34AD: pure field read first (see addC).
      if (c.fp.profile() == Addr.Profile.NATIVE
          && Boolean.getBoolean("ghcjvm.allowUserFfi")) {
        continue;
      }
      // Pinned &free mirror of runCFinalizers (admitted at either flag).
      if (MallocOps.isPinnedFreeAddress(c.fp)) {
        continue;
      }
      if (c.flag != 0) {
        throw coldNonzeroFlag();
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
      if (cFinalizers != null) {
        due = new ArrayList<>(cFinalizers);
      } else {
        due = singleC == null ? List.of() : List.of(singleC);
      }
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

  /**
   * Note [Weak lock order and deadlock diagnosis]
   *
   * <p>Stripe monitors, the pass-bookkeeping monitor ({@link #PASS_LOCK}),
   * and instance monitors are always taken sequentially, never nested: the
   * mutators ({@link #insert}, {@link #addC}, {@link #bounceIfTriggered})
   * release the instance monitor before touching stripe or pass state, the
   * pass ({@link WeakTrace}) runs with the world stopped, and the sweeps
   * ({@link #sweepDead}) unlink after every instance monitor is released.
   * That total order is why concurrent {@code deRefWeak#} / {@code
   * finalizeWeak#} / {@code addCFinalizerToWeak#} calls cannot deadlock:
   * every path holds at most one monitor at a time. The two seams below
   * make the order observable to the RTS triad's bounded deadlock probe
   * (concurrent hammer with a bounded join plus a same-monitor nesting
   * assertion): the owning stripe lock of a wrapper, and whether the
   * calling thread currently holds that wrapper's instance monitor.
   */
  static Object stripeLockFor(Weak w) {
    if (w == null) {
      throw new NullPointerException("Weak.stripeLockFor");
    }
    return STRIPE_LOCKS[w.stripe];
  }

  static boolean holdsInstanceLock(Weak w) {
    if (w == null) {
      throw new NullPointerException("Weak.holdsInstanceLock");
    }
    return Thread.holdsLock(w);
  }

  /** Whether a pass is owed (registry trigger). */
  static boolean isPendingPass() {
    return pendingPass;
  }

  /** Current registry size, live plus unswept (test observable). */
  static int registrySize() {
    return totalLiveCount.get();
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
    ArrayList<Weak> out = new ArrayList<>(Math.max(16, totalLiveCount.get()));
    for (int i = 0; i < NSTRIPES; i++) {
      synchronized (STRIPE_LOCKS[i]) {
        for (Weak w = STRIPE_HEADS[i].next; w != STRIPE_HEADS[i]; w = w.next) {
          out.add(w);
        }
      }
    }
    return out;
  }

  /**
   * Claim {@code LIVE -> DEAD} under the instance monitor. Single winner;
   * losers observe a previous claim (explicit or pass) and must not double
   * schedule.
   */
  static boolean claimDead(Weak w) {
    synchronized (w) {
      if (w.stateAcquire() != LIVE) {
        return false;
      }
      // See Note [Weak monitor-held claim store].
      STATE.setRelease(w, DEAD);
      return true;
    }
  }

  /** Take and clear the attached C finalizers under the instance monitor. */
  static List<CFinalizer> takeCFinalizers(Weak w) {
    synchronized (w) {
      if (w.cFinalizers != null) {
        List<CFinalizer> due = new ArrayList<>(w.cFinalizers);
        w.cFinalizers = null;
        return due;
      }
      if (w.singleC == null) {
        return List.of();
      }
      List<CFinalizer> due = List.of(w.singleC);
      w.singleC = null;
      return due;
    }
  }

  /**
   * M3 pre-staged pass claim: snapshot, allocate, claim, and clear atomically
   * under the instance monitor, with every allocation before the winning CAS,
   * so allocation failure leaves the weak LIVE (retryable next pass) and never
   * orphans claimed work. Returns the frozen {@link WeakTrace.Death} delivery
   * record on a win, {@code null} on a loss (another claim won first, or the
   * C backing failed validation after the batch pre-check — e.g. a concurrent
   * {@code ghcjvm.allowUserFfi} flip — so the weak stays LIVE instead of
   * throwing mid-commit past already-claimed siblings
   * (See Note [Weak Drain Invalid-Finalizer Abort] in WeakTrace)). The
   * caller pre-sizes its output lists so publishing the record grows
   * nothing.
   */
  static WeakTrace.Death claimPassDeath(Weak w) {
    synchronized (w) {
      if (w.stateAcquire() != LIVE) {
        return null;
      }
      Object[] triple = new Object[] {w.key, w.value, w.action};
      // No-finalizer fast path: a null backing stays null into the Death
      // record (which maps it to an immutable empty list), so finalizer-free
      // deaths allocate no C-finalizer list at all. W29AN: a lone scalar
      // finalizer travels in a one-element list (no deque was ever built).
      ArrayList<CFinalizer> due;
      if (w.cFinalizers != null) {
        due = new ArrayList<>(w.cFinalizers);
      } else if (w.singleC != null) {
        due = new ArrayList<>(1);
        due.add(w.singleC);
      } else {
        due = null;
      }
      // D-099: validate before the winning claim so a refusal leaves the
      // weak LIVE (retryable next pass) instead of dropping the Death
      // record's Haskell action after the claim already won. A refusal here
      // (only reachable on a concurrent admission-flag flip after the batch
      // pre-check) is a lost claim, never a mid-commit throw past
      // already-claimed siblings.
      try {
        validateCFinalizers(due == null ? List.of() : due);
      } catch (IllegalStateException e) {
        return null;
      }
      WeakTrace.Death death =
          new WeakTrace.Death(w, triple[0], triple[1], triple[2], due);
      // See Note [Weak monitor-held claim store]: the same-monitor LIVE
      // pre-check at method entry already decided the winner, so publish with
      // a release store instead of a redundant compare-and-set.
      STATE.setRelease(w, DEAD);
      w.cFinalizers = null;
      w.singleC = null;
      w.key = null;
      w.value = null;
      w.action = null;
      return death;
    }
  }

  /**
   * Drop one wrapper from the registry (explicit-finalize cleanup): an
   * immediate $O(1)$ unlink, sequential after the instance monitor is
   * released, so explicitly finalized weaks never sit dead in the registry
   * waiting for a pass.
   */
  private static void sweepOne(Weak w) {
    unlink(w);
  }

  /**
   * Drop every claimed death from the registry after a completed pass: one
   * $O(1)$ unlink per death under its own stripe monitor, never scanning
   * the survivors. Fail-closed contracts: a null list is a programming
   * error (explicit {@link NullPointerException}), and a null element is
   * refused deterministically instead of faulting deep inside the splice.
   */
  static void sweepDead(List<Weak> dead) {
    if (dead == null) {
      throw new NullPointerException("Weak.sweepDead");
    }
    for (Weak w : dead) {
      if (w == null) {
        throw new IllegalArgumentException("Weak.sweepDead null element");
      }
      unlink(w);
    }
  }

  /**
   * Record the pass outcome: refresh the trigger baseline, arm or disarm the
   * hard-cap refusal, and clear the pending flag. Called exactly once per
   * pass, after the deferred clear (or after an abort, with no clears).
   *
   * <p>The baseline is the registry size the pass started from: live
   * survivors plus claimed deaths on the commit path (See Note [Weak
   * trigger baseline counts claimed deaths] in {@link WeakTrace}), the
   * candidate count on the abort path. The next trigger is
   * {@code max(TRIGGER_MIN, 2*baseline)}, so pass spacing doubles per
   * pass instead of resetting to {@code TRIGGER_MIN} after mass deaths.
   */
  static void notePass(boolean failed, int baseline) {
    synchronized (PASS_LOCK) {
      sizeAfterLastPass = baseline;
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
    pendingPass = true;
  }

  /**
   * Synthetic BLOCKED gate fiber for a stopped-world pass entry at a safe
   * point whose parked fiber cannot serve as the pass entry (the YIELD
   * boundary and shutdown; the fiber itself is mid-flight or terminal).
   * The gate is never registered with any scheduler, so its stack is
   * never a semantic root — it only satisfies the pass entry gate
   * ({@code BLOCKED} plus a {@link ReEnter} resume descriptor), exactly
   * as the former inline constructions in {@code Scheduler} did. Fresh
   * per call: a gate never outlives the pass it admits.
   */
  static Fiber passGate() {
    Fiber gate = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    gate.pushInfo(Stop.frame(0, 1));
    gate.state = FiberState.BLOCKED;
    gate.next = ReEnter.frame();
    return gate;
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
   * the owed pass before resuming it. On a single-capability scheduler the
   * YIELD-boundary service then drains the claimed deaths' finalizer
   * fibers synchronously (see {@code Scheduler}) before this fiber
   * resumes, so Haskell and C finalizers for objects collected by this
   * cycle have run by the time {@code performGC} returns to Haskell code
   * — unless a finalizer BLOCKS, in which case it stays queued for its
   * ordinary wake and completion is not promised (INV-HEAP-003). A
   * multi-capability scheduler has no stopped-world handshake yet: the
   * owed pass is preserved (never run unsafely mid-mutation) for a later
   * single-capability boundary or shutdown.
   *
   * @throws NullPointerException when {@code f} is null
   */
  public static int performGc(Fiber f) {
    if (f == null) {
      throw new NullPointerException("performGC fiber");
    }
    Arrays.fill(f.r, null);
    // Preserve an installed ResumePoint (the emitted-code contract above):
    // the pass services at the YIELD boundary and the fiber must wake at
    // its own return point so post-GC finalizer checks (weak001) resume
    // the caller, never a generic continue. Only a missing/plain next
    // takes the shared ContinueResume frame (see bounceIfTriggered).
    if (!Dispatcher.hasResumeNext(f.next)) {
      f.next = ContinueResume.frame();
    }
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

  /**
   * Test isolation: drop the registry and reset pass bookkeeping. Bumps
   * the epoch first so stale shells can never unlink from the fresh
   * registry. Call with no concurrent mutators (as the existing tests do).
   */
  static void resetForTest() {
    synchronized (PASS_LOCK) {
      registryEpoch++;
      for (int i = 0; i < NSTRIPES; i++) {
        synchronized (STRIPE_LOCKS[i]) {
          STRIPE_HEADS[i].prev = STRIPE_HEADS[i];
          STRIPE_HEADS[i].next = STRIPE_HEADS[i];
        }
      }
      totalLiveCount.set(0);
      sizeAfterLastPass = 0;
      pendingPass = false;
      lastPassFailed = false;
    }
  }
}
