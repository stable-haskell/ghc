// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.lang.ref.Reference;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

/**
 * An updatable thunk (Goal 0006; ADR 0013; W1.7 Hello subset).
 *
 * <p>States are only {@link #UNEVALUATED}, {@link #BLACKHOLE} and
 * {@link #INDIRECTION}. Claim is a CAS; the result is published with a
 * release store on the state after a release store of the payload.
 * Observers acquire the state, then acquire the payload.
 *
 * <p>R3F-4 happens-before chain (INV-RTS-004). Since R3-4 an
 * {@link #INDIRECTION} over an {@link ApStack} can be re-claimed and
 * re-published, so a reader that acquired an old INDIRECTION may read a
 * payload written later by a different publisher. The payload therefore
 * carries its own release/acquire pair: the writer's
 * {@code PAYLOAD.setRelease} is program-ordered before its
 * {@code STATE.setRelease}, and the reader's {@code PAYLOAD.getAcquire} is
 * program-ordered after its {@code STATE.getAcquire}. Whichever payload
 * write the acquire observes — the old suspension or the new value — the
 * acquire synchronizes with that write's release, so the object the reader
 * acts on is always safely published. The remaining benign race is
 * <em>which</em> payload is seen: entering a stale suspension re-claims
 * (a lost CAS retries into park-or-share), never a torn object.
 *
 * <p>Hello subset: black-hole waiters park through {@link Fiber#park} with
 * {@link WaitEdge.Kind#BLACK_HOLE} and wake via {@link MessageBlackHoleWake}
 * when a scheduler is attached (RC-1). BH-2: {@link #postWake} never writes
 * {@code fiber.r[0]} outside {@link RtsLock#LOCK} — park already installed
 * {@code r[0]} for {@link ReEnter}, so wake writes nothing. BH-6 re-entry
 * uses {@link EnterUpdatee}. Reclaim is out of Hello scope (BH-3); entering
 * your own black hole raises {@code <<loop>>} (LOW-1, BH-4).
 */
public final class Thunk implements Blocker {
  public static final int UNEVALUATED = 0;
  public static final int BLACKHOLE = 1;
  public static final int INDIRECTION = 2;

  private static final VarHandle STATE;
  private static final VarHandle PAYLOAD;
  private static final AtomicLong NEXT_EDGE = new AtomicLong(1L);

  static {
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      STATE = lookup.findVarHandle(Thunk.class, "state", int.class);
      PAYLOAD = lookup.findVarHandle(Thunk.class, "payload", Object.class);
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

  /** Entry descriptor; kind {@link Abi#THUNK}. */
  public final Info info;

  /**
   * True exactly for a static-origin (CAF) thunk cell, false for a dynamic
   * thunk. Set once at construction ({@code caf=false} by the plain
   * constructors, {@code caf=true} only via the trusted {@link #cafThunk}
   * factory); final-field safe publication covers every reader. Empty env
   * is not a discriminator: a dynamic thunk may capture nothing and a CAF
   * cell still carries this bit. Only the three integrator-owned CAF call
   * sites (the two Codegen CAF emission sites plus {@code Linker.cafCell})
   * use {@link #cafThunk}; {@link #linkHolder} stays dynamic.
   */
  public final boolean caf;

  /** Free word-lane variables captured at allocation (empty for a closed CAF). */
  private long[] words;
  /** Free reference-lane variables captured at allocation. */
  private Object[] refs;

  /**
   * Inline environment shapes (WT-W3-FLAT-THUNKS). The five flat shapes
   * keep the captured environment in {@link #w0}/{@link #r0}/{@link #r1}
   * with {@link #words}/{@link #refs} aliased to the shared empty
   * instances, so no payload array is ever allocated or cloned.
   * {@link #ENV_ARRAY} is the general shape backed by {@code words[]}
   * and {@code refs[]}.
   */
  private static final byte ENV_EMPTY = 0;
  private static final byte ENV_R1 = 1;
  private static final byte ENV_R2 = 2;
  private static final byte ENV_W1 = 3;
  private static final byte ENV_W1R1 = 4;
  private static final byte ENV_ARRAY = 5;

  /** Which inline/array representation the captured environment uses. */
  private byte envShape;
  /** Captured word for {@link #ENV_W1} and {@link #ENV_W1R1}. */
  private long w0;
  /** Captured ref for {@link #ENV_R1}, {@link #ENV_R2}, {@link #ENV_W1R1}. */
  private Object r0;
  /** Second captured ref for {@link #ENV_R2}. */
  private Object r1;

  private int state;
  /**
   * Published result (value, {@link RaiseClosure}, or {@link ApStack}).
   * Written with {@code PAYLOAD.setRelease}, read with
   * {@code PAYLOAD.getAcquire} (R3F-4); the litmus plant below is the only
   * plain writer, deliberately.
   */
  private Object payload;
  /**
   * Claiming fiber while {@link #BLACKHOLE}; null otherwise (LOW-1).
   * Set after a won claim CAS, cleared before the publishing release store
   * (or before a revert CAS; R3-6). A stale null only parks another fiber,
   * which is the safe default; the owner always observes its own claim.
   */
  private Fiber owner;
  /**
   * Waiters parked under {@link RtsLock#LOCK}; lazily allocated. Volatile
   * for the {@link #wakeWaiters} fast path: a publisher that observes no
   * waiters returns without taking the lock. No wakeup is lost: every
   * parker re-checks the state under the lock before linking and again
   * after linking, so a publish that slips between the fast-path read and
   * the link is still observed by the parker itself (INV-RTS-004).
   */
  private volatile List<Waiter> waiters;
  /**
   * Volatile waiter-presence flag (INV-RTS-004). Set under {@link
   * RtsLock#LOCK} when a waiter links, cleared under the lock when the
   * last waiter leaves. The fast path reads this volatile before touching
   * the list; the list itself is only ever traversed or mutated under the
   * lock.
   */
  private volatile boolean hasWaiters;
  /** {@link #link} target while a park is in flight under the lock. */
  private Waiter linking;

  private static final long[] EMPTY_WORDS = new long[0];
  private static final Object[] EMPTY_REFS = new Object[0];
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  public Thunk(Info info) {
    this(info, EMPTY_WORDS, EMPTY_REFS, false);
  }

  public Thunk(Info info, long[] words, Object[] refs) {
    this(info, words, refs, false);
  }

  private Thunk(Info info, long[] words, Object[] refs, boolean caf) {
    if (info == null || info.kind != Abi.THUNK || info.code == null) {
      throw new IllegalArgumentException("thunk requires a THUNK Info with a Code");
    }
    this.info = info;
    this.caf = caf;
    int nw = words == null ? 0 : words.length;
    int nr = refs == null ? 0 : refs.length;
    if (nw == 0 && nr == 0) {
      this.envShape = ENV_EMPTY;
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
    } else if (nw == 0 && nr == 1) {
      this.envShape = ENV_R1;
      this.r0 = refs[0];
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
    } else if (nw == 0 && nr == 2) {
      this.envShape = ENV_R2;
      this.r0 = refs[0];
      this.r1 = refs[1];
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
    } else if (nw == 1 && nr == 0) {
      this.envShape = ENV_W1;
      this.w0 = words[0];
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
    } else if (nw == 1 && nr == 1) {
      this.envShape = ENV_W1R1;
      this.w0 = words[0];
      this.r0 = refs[0];
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
    } else {
      this.envShape = ENV_ARRAY;
      this.words =
          words == null || words.length == 0 ? EMPTY_WORDS : (FAST_RUNTIME ? words : words.clone());
      this.refs =
          refs == null || refs.length == 0 ? EMPTY_REFS : (FAST_RUNTIME ? refs : refs.clone());
    }
    this.state = UNEVALUATED;
  }

  /**
   * Flat-shape constructor: stores the captured environment inline in
   * {@link #w0}/{@link #r0}/{@link #r1} with the array lanes aliased to
   * the shared empty instances. Zero array allocations, zero clones.
   */
  private Thunk(Info info, byte shape, long w0, Object r0, Object r1) {
    if (info == null || info.kind != Abi.THUNK || info.code == null) {
      throw new IllegalArgumentException("thunk requires a THUNK Info with a Code");
    }
    this.info = info;
    this.caf = false;
    this.envShape = shape;
    this.w0 = w0;
    this.r0 = r0;
    this.r1 = r1;
    this.words = EMPTY_WORDS;
    this.refs = EMPTY_REFS;
    this.state = UNEVALUATED;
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
    return cafThunk(info, EMPTY_WORDS, EMPTY_REFS);
  }

  /**
   * Trusted factory for a static-origin (CAF) thunk cell with the given
   * captured environment (null arrays become empty; defensive clones).
   * Same validation as the plain constructors; sets {@link #caf} to
   * true. Reserved for the three integrator-owned CAF call sites (the
   * two Codegen CAF emission sites plus {@code Linker.cafCell}).
   */
  public static Thunk cafThunk(Info info, long[] words, Object[] refs) {
    return new Thunk(info, words, refs, true);
  }

  /**
   * Dynamic-thunk factory mirroring the {@code (Info, long[], Object[])}
   * constructor. Null or empty lanes canonicalize to the shared
   * {@code EMPTY_WORDS} / {@code EMPTY_REFS} instances via the
   * constructor, so zero-capture thunks never retain distinct empty
   * array instances.
   */
  public static Thunk of(Info info, long[] words, Object[] refs) {
    return new Thunk(info, words, refs, false);
  }

  /** Zero-capture dynamic thunk (shares the canonical empty lanes). */
  public static Thunk of0(Info info) {
    return new Thunk(info, ENV_EMPTY, 0L, null, null);
  }

  /** Single-reference-capture dynamic thunk. */
  public static Thunk ofRef1(Info info, Object r0) {
    return new Thunk(info, ENV_R1, 0L, r0, null);
  }

  /** Two-reference-capture dynamic thunk. */
  public static Thunk ofRef2(Info info, Object r0, Object r1) {
    return new Thunk(info, ENV_R2, 0L, r0, r1);
  }

  /** Single-word-capture dynamic thunk. */
  public static Thunk ofWord1(Info info, long w0) {
    return new Thunk(info, ENV_W1, w0, null, null);
  }

  /** One-word plus one-reference capture dynamic thunk. */
  public static Thunk ofWord1Ref1(Info info, long w0, Object r0) {
    return new Thunk(info, ENV_W1R1, w0, r0, null);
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
    if (value instanceof Thunk t && t.info == HOLDER_INFO && t.stateAcquire() == INDIRECTION) {
      Object p = t.payload();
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

  /**
   * Install free variables after construction (recursive let groups allocate
   * thunks first, then fill environments that name siblings). The five small
   * shapes canonicalize to the inline scalar lanes (no array payload); larger
   * shapes use the general array lanes.
   */
  public void setEnv(long[] words, Object[] refs) {
    if (state != UNEVALUATED) {
      throw new IllegalStateException("thunk environment set after entry");
    }
    long[] w = (words == null || words.length == 0) ? EMPTY_WORDS : words;
    Object[] r = (refs == null || refs.length == 0) ? EMPTY_REFS : refs;
    this.w0 = 0L;
    this.r0 = null;
    this.r1 = null;
    if (w.length == 0 && r.length == 0) {
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
      this.envShape = ENV_EMPTY;
    } else if (w.length == 0 && r.length == 1) {
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
      this.r0 = r[0];
      this.envShape = ENV_R1;
    } else if (w.length == 0 && r.length == 2) {
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
      this.r0 = r[0];
      this.r1 = r[1];
      this.envShape = ENV_R2;
    } else if (w.length == 1 && r.length == 0) {
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
      this.w0 = w[0];
      this.envShape = ENV_W1;
    } else if (w.length == 1 && r.length == 1) {
      this.words = EMPTY_WORDS;
      this.refs = EMPTY_REFS;
      this.w0 = w[0];
      this.r0 = r[0];
      this.envShape = ENV_W1R1;
    } else {
      this.words = w.length == 0 ? EMPTY_WORDS : (FAST_RUNTIME ? w : w.clone());
      this.refs = r.length == 0 ? EMPTY_REFS : (FAST_RUNTIME ? r : r.clone());
      this.envShape = ENV_ARRAY;
    }
  }

  /**
   * Install a single-reference environment after construction. Pre-publication
   * only: refuses once the thunk has been entered. Clears every other lane.
   */
  public void setEnvRef1(Object r0) {
    if (state != UNEVALUATED) {
      throw new IllegalStateException("thunk environment set after entry");
    }
    this.words = EMPTY_WORDS;
    this.refs = EMPTY_REFS;
    this.w0 = 0L;
    this.r0 = r0;
    this.r1 = null;
    this.envShape = ENV_R1;
  }

  /**
   * Install a two-reference environment after construction. Pre-publication
   * only: refuses once the thunk has been entered. Clears every other lane.
   */
  public void setEnvRef2(Object r0, Object r1) {
    if (state != UNEVALUATED) {
      throw new IllegalStateException("thunk environment set after entry");
    }
    this.words = EMPTY_WORDS;
    this.refs = EMPTY_REFS;
    this.w0 = 0L;
    this.r0 = r0;
    this.r1 = r1;
    this.envShape = ENV_R2;
  }

  /**
   * Install a single-word environment after construction. Pre-publication
   * only: refuses once the thunk has been entered. Clears every other lane.
   */
  public void setEnvWord1(long w0) {
    if (state != UNEVALUATED) {
      throw new IllegalStateException("thunk environment set after entry");
    }
    this.words = EMPTY_WORDS;
    this.refs = EMPTY_REFS;
    this.w0 = w0;
    this.r0 = null;
    this.r1 = null;
    this.envShape = ENV_W1;
  }

  /**
   * Install a one-word plus one-reference environment after construction.
   * Pre-publication only: refuses once the thunk has been entered. Clears
   * every other lane.
   */
  public void setEnvWord1Ref1(long w0, Object r0) {
    if (state != UNEVALUATED) {
      throw new IllegalStateException("thunk environment set after entry");
    }
    this.words = EMPTY_WORDS;
    this.refs = EMPTY_REFS;
    this.w0 = w0;
    this.r0 = r0;
    this.r1 = null;
    this.envShape = ENV_W1R1;
  }

  /** Acquire-read the state. */
  public int stateAcquire() {
    return (int) STATE.getAcquire(this);
  }

  /**
   * The indirectee after a successful publish; null otherwise. Acquire-read
   * (R3F-4): pairs with the publisher's {@code PAYLOAD.setRelease}.
   */
  public Object payload() {
    return PAYLOAD.getAcquire(this);
  }

  /**
   * GC-trace accessors (Goal 0024 weak family, U-THUNK-ENV). The
   * captured environment arrays are written once (cloned) in the
   * constructors and never mutated afterwards, so the live views are
   * safe to read at a GC safe point without a lock; callers must
   * neither mutate nor retain them past the pass. {@link
   * #blackholeOwner} is a plain read of the LOW-1 claim field, valid
   * only at a safe point (single-cap pass first).
   */
  public Object[] refs() {
    switch (envShape) {
      case ENV_R1:
        return new Object[] {r0};
      case ENV_R2:
        return new Object[] {r0, r1};
      case ENV_W1R1:
        return new Object[] {r0};
      case ENV_ARRAY:
        return refs;
      default:
        return EMPTY_REFS;
    }
  }

  public long[] words() {
    switch (envShape) {
      case ENV_W1:
        return new long[] {w0};
      case ENV_W1R1:
        return new long[] {w0};
      case ENV_ARRAY:
        return words;
      default:
        return EMPTY_WORDS;
    }
  }

  /**
   * Number of captured reference-lane variables (mirrors {@link Con#refCount}).
   * Zero-allocation on every shape: the flat shapes read the inline fields.
   */
  public int refCount() {
    switch (envShape) {
      case ENV_R1:
      case ENV_W1R1:
        return 1;
      case ENV_R2:
        return 2;
      case ENV_ARRAY:
        return refs.length;
      default:
        return 0;
    }
  }

  /**
   * Captured reference-lane variable {@code i} (mirrors {@link Con#ref}).
   * Throws {@link IndexOutOfBoundsException} when this shape carries no
   * {@code i}-th reference. Zero-allocation on every shape.
   */
  public Object refAt(int i) {
    switch (envShape) {
      case ENV_R1:
      case ENV_W1R1:
        if (i == 0) {
          return r0;
        }
        break;
      case ENV_R2:
        if (i == 0) {
          return r0;
        }
        if (i == 1) {
          return r1;
        }
        break;
      case ENV_ARRAY:
        if (i >= 0 && i < refs.length) {
          return refs[i];
        }
        break;
      default:
        break;
    }
    throw new IndexOutOfBoundsException("thunk carries no reference field " + i);
  }

  /**
   * Number of captured word-lane variables (mirrors {@link Con#wordCount}).
   * Zero-allocation on every shape.
   */
  public int wordCount() {
    switch (envShape) {
      case ENV_W1:
      case ENV_W1R1:
        return 1;
      case ENV_ARRAY:
        return words.length;
      default:
        return 0;
    }
  }

  /**
   * Captured word-lane variable {@code i} (mirrors {@link Con#word}).
   * Throws {@link IndexOutOfBoundsException} when this shape carries no
   * {@code i}-th word. Zero-allocation on every shape.
   */
  public long wordAt(int i) {
    switch (envShape) {
      case ENV_W1:
      case ENV_W1R1:
        if (i == 0) {
          return w0;
        }
        break;
      case ENV_ARRAY:
        if (i >= 0 && i < words.length) {
          return words[i];
        }
        break;
      default:
        break;
    }
    throw new IndexOutOfBoundsException("thunk carries no word field " + i);
  }

  public Fiber blackholeOwner() {
    return owner;
  }

  @Override
  public Interruptibility interruptibility() {
    return Interruptibility.UNINTERRUPTIBLE;
  }

  @Override
  public void link(Fiber fiber, WaitEdge edge) {
    if (linking == null || linking.fiber != fiber || linking.edge != edge) {
      throw new IllegalStateException("Thunk.link without park staging");
    }
    if (waiters == null) {
      waiters = new ArrayList<>();
    }
    waiters.add(linking);
    hasWaiters = true;
    linking = null;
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

  /**
   * Publish {@code value} as the thunk's result. Caller must be the claim
   * owner, except that the linker publishes unclaimed factory link holders
   * (RTS-owned factory per XR-6). Payload is release-written (R3F-4: pairs
   * with the reader's {@code PAYLOAD.getAcquire}); state is
   * release-published as {@link #INDIRECTION}; waiters are woken exactly
   * once.
   */
  public void publish(Object value) {
    PAYLOAD.setRelease(this, value);
    owner = null;
    STATE.setRelease(this, INDIRECTION);
    // INV-HEAP-002: the captured environment is semantically unreachable
    // once the indirection is published (reachability follows the payload
    // for INDIRECTION; gate primops refuse non-UNEVALUATED thunks), so
    // release the lanes the shape actually holds for the lifetime of this
    // indirection cell. Flat shapes already alias the canonical empty
    // arrays, so only their live inline fields are cleared.
    switch (envShape) {
      case ENV_EMPTY -> { }
      case ENV_R1 -> r0 = null;
      case ENV_R2 -> {
        r0 = null;
        r1 = null;
      }
      case ENV_W1 -> w0 = 0L;
      case ENV_W1R1 -> {
        w0 = 0L;
        r0 = null;
      }
      default -> {
        w0 = 0L;
        r0 = null;
        r1 = null;
        words = EMPTY_WORDS;
        refs = EMPTY_REFS;
      }
    }
    envShape = ENV_EMPTY;
    wakeWaiters();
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
   */
  public void publishRaise(HsException ex) {
    PAYLOAD.setRelease(this, new RaiseClosure(ex));
    owner = null;
    STATE.setRelease(this, INDIRECTION);
    // INV-HEAP-002: same captured-environment release as #publish.
    envShape = ENV_EMPTY;
    w0 = 0L;
    r0 = null;
    r1 = null;
    words = EMPTY_WORDS;
    refs = EMPTY_REFS;
    wakeWaiters();
  }

  /**
   * Publish an {@link ApStack} as the thunk result after asynchronous
   * interruption (Goal 0008). Waiters wake exactly once; the body is not
   * reverted to {@link #UNEVALUATED}.
   */
  public void publishApStack(ApStack ap) {
    publish(ap);
  }

  /**
   * Enter this thunk on {@code f}. Convention: the thunk reference is in
   * {@code f.r[0]} on {@link Abi#ENTER}. Returns the next dispatcher status.
   */
  public int enter(Fiber f) {
    int s = (int) STATE.getAcquire(this);
    if (s == INDIRECTION) {
      // R3F-4: acquire the payload; a later claim + publish may have
      // overwritten the suspension this state read observed.
      return enterIndirectee(f, PAYLOAD.getAcquire(this));
    }
    if (s == BLACKHOLE) {
      return parkWaiter(f);
    }
    if (!STATE.compareAndSet(this, UNEVALUATED, BLACKHOLE)) {
      return Abi.ENTER;
    }
    owner = f;
    return beginEvaluation(f);
  }

  /**
   * Test/harness: CAS claim without running the body. Records no owner;
   * LOW-1 self-detection needs a real {@link #enter}.
   */
  boolean tryClaimForTest() {
    return STATE.compareAndSet(this, UNEVALUATED, BLACKHOLE);
  }

  /** Test/harness: push the UPDATE frame and point {@code f} at the body. */
  void installUpdateFrameForTest(Fiber f) {
    if (!f.reserve(0, 2)) {
      throw new IllegalStateException(f.faultMessage());
    }
    f.pushR(this);
    f.pushInfo(ThunkUpdate.frame());
    f.r[0] = null;
  }

  /**
   * Litmus L1 plant: release-publish state before the payload write so an
   * observer can see {@link #INDIRECTION} with a stale payload. Deliberately
   * bypasses the payload release (plain store): it plants the torn window.
   */
  void plantPublishStateBeforePayload(Object value) {
    STATE.setRelease(this, INDIRECTION);
    payload = value;
  }

  /**
   * Litmus L1 plant observer: plain state read (no acquire) before payload.
   * Paired with {@link #plantPublishStateBeforePayload} under a weak fence.
   */
  int plantStatePlain() {
    return state;
  }

  /**
   * Synchronous unwind of an UPDATE frame (Goal 0007) and BH-1 owner-death
   * revert. CAS {@link #BLACKHOLE} back to {@link #UNEVALUATED} and wake
   * waiters so they retry enter. A lost CAS means already published.
   *
   * <p>D-180: when the stored payload is an {@link ApStack} (the thunk was
   * claimed by {@link #enterIndirectee} over a published suspension, wiping
   * the captured environment), the revert restores {@link #INDIRECTION} over
   * the intact suspension instead of {@link #UNEVALUATED}: the next enter
   * resumes the {@link ApStack} rather than re-running the body with a wiped
   * environment. Waiters wake on both paths. The payload acquire pairs with
   * the publisher's release (R3F-4); the revert CAS itself is volatile.
   */
  public void revertBlackhole() {
    // R3-6: clear the owner BEFORE the revert CAS. A late null after the
    // CAS could erase a new claimer's owner when a dead-fiber revert races
    // a fresh claim (CAS then owner write); clearing first is safe because
    // the CAS only succeeds from BLACKHOLE, where a null owner merely
    // parks a re-entrant fiber instead of raising <<loop>>.
    //
    // R3F-3: the order is pinned by construction, not by test — mutant
    // ownerlate (null-after-CAS restore) survives every check, a known
    // litmus gap next to R3-7. No deterministic interleaving test is
    // feasible without a hook inside this method (R3-3 removed production
    // hooks): single-threaded, both orders are indistinguishable. HB chain
    // (review W1.7-R3-189bff0a, quoted): "the reverter's null write → the
    // reverter's CAS → the claimer's CAS → the claimer's owner = f. The one
    // write that may be spurious is a null written when the CAS fails. That
    // write only parks another fiber, which is the documented safe default.
    // Callers only revert thunks that are still claimed: the dead fiber's
    // UPDATE-frame sweep, and ThunkUpdate.unwind run by the owner."
    owner = null;
    if (PAYLOAD.getAcquire(this) instanceof ApStack ap) {
      // D-180: the claim ran over a published suspension (the captured
      // environment was already wiped by publishApStack). Restore
      // INDIRECTION over the intact ApStack so the next enter resumes it,
      // and wake any parked waiters exactly like the UNEVALUATED path.
      // D-180 P1: when the resumed computation already entered the
      // suspension (ApStack.Enter set entered=true) before the synchronous
      // RAISE unwind, the same instance cannot be re-entered (single-entry
      // invariant). Publish a fresh ApStack over the same immutable frames
      // so the next enter runs to completion; the old instance stays
      // entered forever. Only the BLACKHOLE owner reverts, so no other
      // thread writes PAYLOAD or STATE while state == BLACKHOLE.
      if (stateAcquire() != BLACKHOLE) {
        return;
      }
      if (ap.isEntered()) {
        PAYLOAD.setRelease(this, new ApStack(ap.frames()));
      }
      if (!STATE.compareAndSet(this, BLACKHOLE, INDIRECTION)) {
        return;
      }
      wakeWaiters();
      return;
    }
    if (!STATE.compareAndSet(this, BLACKHOLE, UNEVALUATED)) {
      return;
    }
    wakeWaiters();
  }

  /** Litmus L4: owner-death revert BLACKHOLE → UNEVALUATED (ADR 0013). */
  boolean revertOwnerDeathForTest() {
    return STATE.compareAndSet(this, BLACKHOLE, UNEVALUATED);
  }

  /** Litmus / harness: clear waiters without publishing (isolation). */
  void clearWaitersForTest() {
    synchronized (RtsLock.LOCK) {
      if (waiters != null) {
        waiters.clear();
      }
      hasWaiters = false;
    }
  }

  /**
   * Wake every parked waiter exactly once. The volatile {@link #hasWaiters}
   * fast path skips the {@link RtsLock#LOCK} acquisition entirely when no
   * waiter was ever linked (the common uncontended-update case); the lock
   * is still taken whenever a waiter may exist, and the list is re-checked
   * under it. Parking re-checks the state under the lock both before and
   * after linking, so a concurrent link missed by the fast path still
   * observes the published state itself (INV-RTS-004).
   */
  private void wakeWaiters() {
    if (!hasWaiters) {
      return;
    }
    List<Waiter> ws;
    synchronized (RtsLock.LOCK) {
      if (waiters == null || waiters.isEmpty()) {
        hasWaiters = false;
        return;
      }
      ws = new ArrayList<>(waiters);
      waiters.clear();
      hasWaiters = false;
      for (Waiter w : ws) {
        postWake(w);
      }
    }
  }

  /**
   * BH-2: wake one waiter while holding {@link RtsLock#LOCK}. Never writes
   * {@code fiber.r[0]} outside the lock — in fact it writes nothing at all:
   * {@link #parkWaiter} already installed {@code r[0]} for {@link ReEnter}.
   */
  private void postWake(Waiter w) {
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
    if (!f.reserve(0, 2)) {
      // D-013: the claim (CAS won in enter, owner recorded) is live but no
      // update frame was pushed, so no unwind will sweep it. Revert to
      // UNEVALUATED (owner-clear-before-CAS, waiters woken) before raising,
      // or the thunk stays BLACKHOLE-owned forever.
      revertBlackhole();
      return f.reserveFailed();
    }
    f.pushR(this);
    f.pushInfo(ThunkUpdate.frame());
    switch (envShape) {
      case ENV_EMPTY -> f.r[0] = null;
      case ENV_R1 -> f.r[0] = r0;
      case ENV_R2 -> {
        f.r[0] = r0;
        f.r[1] = r1;
      }
      case ENV_W1 -> {
        f.w[0] = w0;
        f.r[0] = null;
      }
      case ENV_W1R1 -> {
        f.w[0] = w0;
        f.r[0] = r0;
      }
      default -> {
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
    f.next = info;
    return Abi.CONTINUE;
  }

  /**
   * Park {@code f} on this black hole via {@link Fiber#park}. Installs
   * {@link ReEnter} before park (RC-2). Entering your own black hole
   * raises {@code <<loop>>} instead of parking (LOW-1, BH-4).
   */
  private int parkWaiter(Fiber f) {
    synchronized (RtsLock.LOCK) {
      int s = (int) STATE.getAcquire(this);
      if (s == INDIRECTION) {
        // R3F-4: acquire; see enter.
        return enterIndirectee(f, PAYLOAD.getAcquire(this));
      }
      if (s == UNEVALUATED) {
        f.r[0] = this;
        return Abi.ENTER;
      }
      if (owner == f) {
        return f.raise(new HsException(HsException.USER, RtsExceptions.nonTermination()));
      }
      WaitEdge edge = new WaitEdge(WaitEdge.Kind.BLACK_HOLE,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, this, f, NEXT_EDGE.getAndIncrement());
      f.next = ReEnter.frame();
      f.r[0] = this;
      linking = new Waiter(f, edge);
      try {
        Fiber.park(f, this, edge);
      } finally {
        linking = null;
      }
      int again = (int) STATE.getAcquire(this);
      if (again == INDIRECTION || again == UNEVALUATED) {
        unlink(f, edge);
        f.blockedOn = null;
        f.waitToken = null;
        f.state = FiberState.RUNNING;
        if (again == INDIRECTION) {
          // R3F-4: acquire; see enter.
          return enterIndirectee(f, PAYLOAD.getAcquire(this));
        }
        f.r[0] = this;
        return Abi.ENTER;
      }
    }
    if (f.scheduler != null) {
      f.scheduler.block(f);
    }
    return Abi.BLOCK;
  }

  private boolean unlink(Fiber fiber, Object token) {
    if (waiters == null) {
      return false;
    }
    for (Iterator<Waiter> it = waiters.iterator(); it.hasNext();) {
      Waiter w = it.next();
      if (w.fiber == fiber && (token == null || w.edge == token)) {
        it.remove();
        if (waiters.isEmpty()) {
          hasWaiters = false;
        }
        return true;
      }
    }
    return false;
  }

  private int enterIndirectee(Fiber f, Object p) {
    if (p instanceof RaiseClosure rc) {
      return f.raise(rc.exception());
    }
    if (p instanceof ApStack ap) {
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
      if (!STATE.compareAndSet(this, INDIRECTION, BLACKHOLE)) {
        f.r[0] = this;
        return Abi.ENTER;
      }
      owner = f;
      if (PAYLOAD.getAcquire(this) != ap) {
        // ABA: a publish landed between our state read and the won CAS,
        // so the snapshot is stale. Restore the current payload and
        // retry; the spurious claim costs at most a spurious park.
        // R3F-4: the re-read acquires, pairing with that publish.
        Object current = PAYLOAD.getAcquire(this);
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
      f.next = ap.entry();
      f.r[0] = null;
      return Abi.CONTINUE;
    }
    f.r[0] = p;
    return Abi.RETURN;
  }

  void dropWaiterForAsync(Fiber f) {
    synchronized (RtsLock.LOCK) {
      unlink(f, f.waitToken);
    }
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
