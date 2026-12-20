// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;

/**
 * One scheduler capability (Goal 0009/0010). The carrier thread is not semantic.
 *
 * <p><b>Ownership (W1.2 Addition A / O2T-D2):</b> at most one carrier thread may
 * run this capability at a time. Binding is per capability <em>loop</em>, not per
 * step: {@link Scheduler#bindCarrier} when the carrier starts running this
 * capability, {@link Scheduler#unbindCarrier(int)} when it stops; between steps
 * the binding stays. A second concurrent binder faults loudly (O2T-D1 CAS).
 */
public final class Capability {
  /**
   * Direct {@link VarHandle} for the {@code carrier} field: volatile CAS for
   * bind/unbind (identical semantics to the previous {@code
   * AtomicReferenceFieldUpdater}, intrinsified by C2) plus {@code getOpaque}
   * for the hot self-equality gates ({@link #carrierOpaque}). See Note
   * [Single-Carrier Opaque Identity Read] in {@link RtsSwitchPoints} for the
   * verdict-equivalence proof (the same self-equality argument covers the
   * per-capability carrier check: only the bound carrier thread observes
   * itself, every other value compares unequal).
   */
  private static final VarHandle CARRIER;

  static {
    try {
      CARRIER =
          MethodHandles.lookup().findVarHandle(Capability.class, "carrier", Thread.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  public final int id;

  /**
   * Per-capability IO-manager control descriptor (native
   * {@code getCapability(cap_no)->iomgr->control_fd} in {@code rts/IOManager.c},
   * initialised to {@code -1} at capability creation there and here). Written
   * only through {@link EventManagerStore#setIOManagerControlFd(Fiber, int, int)},
   * which resolves the capability inside the running fiber's own scheduler, so
   * schedulers never share a cell. Volatile: the native store is a relaxed
   * store read by the capability's manager; a volatile write is the JVM
   * analogue that keeps the last-set value coherently observable. {@code -1}
   * is the absent/reset sentinel (the pinned {@code fd = -1} cleanup sites).
   * The JVM scheduler never parks on this descriptor, so setting it re-points
   * nothing and wakes nobody, exactly as record-only.
   */
  volatile int ioManagerControlFd = -1;

  /** Record {@code fd} as this capability's IO-manager control descriptor. */
  void setIOManagerControlFd(int fd) {
    ioManagerControlFd = fd;
  }

  /** The last descriptor recorded for this capability ({@code -1} if unset). */
  public int ioManagerControlFd() {
    return ioManagerControlFd;
  }

  final ArrayDeque<Fiber> runq = new ArrayDeque<>();
  /**
   * Top-down `evalWhnf` staging slots (W41-04 `iso-w41-04`, PRD §4).
   *
   * <p>See Note [Top-Down Capability-Staged evalWhnf Window] in
   * {@link Dispatcher}: level {@code depth} records its claimed thunk in
   * {@code stageThunk[depth]} (top-down, index {@code 0} outermost) plus its
   * return-continuation {@code Info} in {@code stageInfo[depth]}. Java-local
   * `Con` values inside the window never touch {@code Fiber.rs[]} on the
   * fast path, so C2/Graal scalar replacement stays intact; every semantic
   * safe point materializes {@code 0..depth-1} outer-to-inner BEFORE it
   * executes and clears both arrays to {@code null} (INV-HEAP-002: zero
   * root leaks). Sized once per capability (not per fiber or per frame),
   * so the disabled kill-switch state costs only the two idle arrays.
   */
  public static final int SPILL_WINDOW_MAX = 16;
  final Thunk[] stageThunk = new Thunk[SPILL_WINDOW_MAX];
  final Info[] stageInfo = new Info[SPILL_WINDOW_MAX];
  /**
   * Capability-local RUNNING call-scratch lanes (W14-2 amendment to the
   * GOAL-0023 freeze). Exactly one scheduled fiber is dispatched on this
   * capability at a time, so one 256-slot word lane plus one 256-slot
   * reference lane serves every fiber: {@link Dispatcher#run} binds the
   * entering fiber's {@code w}/{@code r} to these arrays and restores its
   * parked handoff slots, and the fiber detaches (saving live state back
   * to its own parked slots) at every yield/park/terminal exit. The lanes
   * stay L1-hot across thousands of context switches while per-fiber
   * footprint drops by the ~3 KiB the private banks used to occupy.
   * Bytecode-compatible: generated code still reads {@code Fiber.w} /
   * {@code Fiber.r} while the fiber is {@code RUNNING}: {@code scratchW}
   * is 2,064 B and {@code scratchR} is 1,040 B, replacing the per-fiber
   * 3,104 B private banks.
   */
  final long[] scratchW = new long[Fiber.REG_CAPACITY];
  final Object[] scratchR = new Object[Fiber.REG_CAPACITY];
  /**
   * Per-capability async harness (DN-3 / TD-2). Bookkeeping only ({@code events} /
   * {@code nextSeq} / {@code lastRaised}); pending/deferred live on the Fiber.
   */
  public final AsyncHarness async = new AsyncHarness();
  /** Per-capability spark deque owned by the scheduler's {@link SparkPool}. */
  public SparkPool sparks;

  /**
   * Wave 22A promotion of the proven ISO-02a winner: budget for
   * depth-bounded direct cross-function tail calls (ADR 0012 §§3–4).
   * Resolved once per process from {@code -Dghcjvm.codegen.tailBudget}
   * (default 24, clamped to 16..32, the same contract as the
   * compiler-side reader): at most this many nested {@code $direct} tail
   * frames separate two dispatcher iterations, so unbounded mutual tail
   * recursion can never overflow the Java stack (INV-STACK-001/004/005).
   * {@link Dispatcher} re-arms it before every {@code code.run};
   * generated code consumes one unit per direct tail link via {@link
   * Fiber#tryEnterBoundedTail} (bounded tail calls are committed on:
   * Wave 22A graduate, no kill switch).
   */
  public static final int TAIL_BUDGET = resolveTailBudget();

  /**
   * Remaining direct tail links for the current dispatch excursion.
   * Rearmed to {@link #TAIL_BUDGET} by the dispatcher; consumed by
   * generated direct tail calls. Plain field (owning carrier only, like
   * the scratch lanes): never a cross-thread handoff.
   */
  public int tailBudget = TAIL_BUDGET;

  private static int resolveTailBudget() {
    int v = 24;
    try {
      v = Integer.parseInt(System.getProperty("ghcjvm.codegen.tailBudget", "24").trim());
    } catch (NumberFormatException | NullPointerException ignored) {
      v = 24;
    }
    return Math.min(32, Math.max(16, v));
  }
  /**
   * W20-3: bounded pool of default-sized fiber overflow-bank pairs for
   * short-lived {@code forkIO} fibers. Opportunistic (never semantic): a
   * missed acquire allocates fresh, a declined release drops for GC.
   */
  final StackBankPool bankPool = new StackBankPool();

  /**
   * Slice G: bounded per-{@link Capability} pool of scrubbed DONE {@link
   * Fiber} carrier shells for short-lived {@code forkIO} fibers (see Note
   * [Slice G fiber carrier recycling] in {@link Fiber}). Opportunistic
   * (never semantic): a missed acquire allocates fresh, a declined release
   * drops for GC. All methods are synchronized on the pool (a leaf lock:
   * pool code never takes {@link RtsLock#LOCK} or any scheduler lock), so
   * acquire outside the global lock and release under it are both safe.
   */
  final CarrierPool carrierPool = new CarrierPool();

  /**
   * Slice G carrier-shell pool. Fixed-size stack (no allocation on either
   * path: acquire returns the shell itself, release stores it). Checkout
   * matches the carrier's fixed stack limit against the forking parent's
   * limit — a recycled shell keeps the stack limit it was built with, so a
   * mismatched shell stays parked for a matching fork.
   */
  static final class CarrierPool {
    /** Maximum retained shells per capability (Slice G tuning: 8). */
    static final int MAX_CARRIERS = 8;

    private final Fiber[] pool = new Fiber[MAX_CARRIERS];
    private int size;
    private long hits;
    private long misses;

    /** Take a scrubbed shell built for {@code stackLimit}, or null. */
    Fiber acquire(int stackLimit) {
      Fiber hit = null;
      synchronized (this) {
        for (int i = size - 1; i >= 0; i--) {
          Fiber f = pool[i];
          if (f != null && f.stackLimit() == stackLimit) {
            pool[i] = pool[size - 1];
            pool[size - 1] = null;
            size--;
            f.inCarrierPool = false;
            hits++;
            hit = f;
            break;
          }
        }
        if (hit == null) {
          misses++;
        }
      }
      // w291-e03: the attribution bump runs after the leaf monitor is
      // released (was inside it): the bump touches the shared counter
      // table, so holding the pool monitor across it lengthened every
      // contended checkout on the fork path. The counter is telemetry
      // only; it is still bumped before acquire returns, so any observer
      // that reads it after this call sees the same value as before
      // (pool state and checkout verdicts are unchanged).
      if (hit != null) {
        // Post-G/H phase attribution: a scrubbed DONE shell was reused.
        RtsCounters.bumpCarrierPoolHit();
      }
      return hit;
    }

    /**
     * Offer a quiescent DONE shell back. The fiber must satisfy {@link
     * Fiber#isQuiescentForCarrierReuse} (checked by the caller under {@link
     * RtsLock#LOCK}); a full pool or a pooled-state violation declines
     * for GC.
     */
    synchronized boolean release(Fiber f) {
      if (f == null || f.inCarrierPool || size >= MAX_CARRIERS) {
        return false;
      }
      pool[size++] = f;
      f.inCarrierPool = true;
      return true;
    }

    /** Retained shells (test introspection). */
    synchronized int pooledCarriers() {
      return size;
    }

    /** Successful checkouts since construction (test introspection). */
    synchronized long acquireHits() {
      return hits;
    }

    /** Empty-pool or limit-mismatch checkouts (test introspection). */
    synchronized long acquireMisses() {
      return misses;
    }
  }

  /**
   * Owner inbox (W1.2 / WE-3). Append under {@link RtsLock#LOCK}; {@link #drainInbox}
   * polls under that lock then applies without holding it across apply (WD-4).
   *
   * <p>W3-5b: the deque is a {@link PendingInbox} so every insertion
   * (owner post, cross-capability forward, migration splice) raises {@link
   * #inboxPending} at the post site with no change to the posting code. The
   * dispatcher fast loop reads the volatile instead of polling an empty
   * queue.
   */
  final ArrayDeque<Message> inbox = new PendingInbox();

  /**
   * W3-5b: set whenever a message is offered to {@link #inbox}, cleared when
   * {@link #drainInbox} starts. Volatile: the post (under {@link RtsLock#LOCK})
   * release-pairs with the dispatcher's acquire read, so a cross-capability
   * post is drained at the next block boundary instead of up to 1024 blocks
   * later. A stale true only costs one extra empty drain, which re-clears it.
   */
  volatile boolean inboxPending;

  /**
   * Pinned {@code cap->putMVars} queue (rts/RtsAPI.c hs_try_putmvar_with_value,
   * threaded lane): puts addressed to a busy capability wait here FIFO and
   * perform — then free their carrier — only when the owner drains at a
   * semantic safe point ({@link #drainInbox}, mirroring scheduleProcessInbox:
   * inbox messages first, then putMVars, looping while either is non-empty).
   * Every compiled {@code hs_try_putmvar} submission queues here — there is
   * no idle-borrow fast path: the specified call is bounded-asynchronous
   * and the compiled ccall runs on a Haskell capability, so the owner
   * alone performs. Guarded by {@link RtsLock#LOCK} (the same section that
   * claims the carrier); enqueue raises {@link #inboxPending} and signals
   * bound carriers so step ingress and dispatcher safe points drain
   * promptly, including a parked bound carrier. Each entry strongly roots
   * its carrier and its {@link MVar} until drained (INV-HEAP-002: pending
   * roots are explicit, never Java locals).
   *
   * <p>{@link ArrayDeque} is not thread-safe, so no thread may read this
   * queue outside {@code RtsLock}: emptiness is witnessed only by {@link
   * #tryPutPending} (set under the lock on enqueue, cleared under the lock
   * only when a drain poll observes the queue empty), never by a racy
   * {@code isEmpty()} probe. {@link #hasPendingWork()} folds the witness
   * into the existing {@link #inboxPending} protocol so scheduler
   * run/idle/deadlock gates see the second queue.
   */
  final ArrayDeque<PendingTryPut> tryPutMVars = new ArrayDeque<>();

  /**
   * Volatile pending witness for {@link #tryPutMVars}: raised under {@link
   * RtsLock#LOCK} on every enqueue, cleared under the same lock only when
   * {@link #drainTryPutMVars} polls the queue empty — enqueue and
   * witness-clear are therefore serialized, and a foreign reader either
   * sees the raised witness or the enqueue has not happened yet.
   */
  volatile boolean tryPutPending;

  /** True when either the owner inbox or the {@code hs_try_putmvar} queue may hold work. */
  boolean hasPendingWork() {
    return inboxPending || tryPutPending;
  }

  /** One queued {@code hs_try_putmvar} put: carrier (freed at drain) + target. */
  static final class PendingTryPut {
    final StableTable.StablePtr carrier;
    final MVar mvar;

    PendingTryPut(StableTable.StablePtr carrier, MVar mvar) {
      this.carrier = carrier;
      this.mvar = mvar;
    }
  }

  /**
   * Drain queued {@code hs_try_putmvar} puts FIFO on this capability's owner
   * (called only from {@link #drainInbox} at safe points). Each entry
   * performs the fiber-free {@link MVar#tryPutValue} of the shared unit and
   * then frees its carrier exactly once (the claim in {@link
   * StablePtrOps#hsTryPutMVar} made this drain the sole freer, via
   * {@link StableTable#freeClaimed}). A stale-free refusal propagates
   * loudly instead of being swallowed: with the claim enforced, it can
   * only mean an ownership breach that must not pass silently.
   */
  private void drainTryPutMVars() {
    for (;;) {
      PendingTryPut p;
      synchronized (RtsLock.LOCK) {
        p = tryPutMVars.pollFirst();
        if (p == null) {
          tryPutPending = false;
        }
      }
      if (p == null) {
        return;
      }
      try {
        p.mvar.tryPutValue(MallocOps.HS_UNIT);
      } finally {
        StableTable.RUNTIME.freeClaimed(p.carrier.id);
      }
    }
  }

  /**
   * Wave 19 Track 4: the fiber currently mounted on this capability's
   * scratch (see {@link Fiber#mountedCap}), or null while none is mounted.
   * Maintained by {@link Fiber#mount} / {@link Fiber#saveAndUnmount} on the
   * owning carrier; read by foreign inbox posters to refresh the running
   * fiber's {@link Fiber#pollFlags} inbox bit promptly. Volatile so a
   * cross-thread post observes the current mount (a missed refresh only
   * delays delivery to the retained 1024-tick periodic drain backstop).
   */
  volatile Fiber mountedFiber;

  /**
   * Wave 10: per-capability ingress cadence counter for the runnable fast
   * path. Read and stepped only by the owning carrier inside {@link
   * Scheduler#stepCapability} / {@link Scheduler#step}, so no
   * synchronization is needed (it replaces the old shared per-scheduler
   * tick, which was unsynchronized across capabilities). Overflow wraps
   * harmlessly; the bounded cadence is preserved.
   */
  int ingressTick;

  /** Inbox deque that raises {@link Capability#inboxPending} on insertion. */
  private final class PendingInbox extends ArrayDeque<Message> {
    private static final long serialVersionUID = 1L;

    private void raised() {
      // W283-s5b: guarded release store -- a burst post that finds the flag
      // already raised skips the MESI-exclusive volatile store (one shared
      // read instead). Verdict-identical: the flag's value is unchanged,
      // the message was already queued by the super call before raised(),
      // and a drain clearing concurrently still observes the queued
      // message through its poll loop / tail isEmpty re-raise, with the
      // 1024-tick periodic drain as backstop (INV-RTS-004).
      //
      // w290-e04: the mounted-fiber leg now runs only on the false->true
      // transition. On a burst post (flag already raised) the mounted
      // fiber's inbox bit is already published: the first post after the
      // last drain marked the then-mounted fiber, and any fiber mounted
      // since refreshed its poll word from this very flag in
      // {@code Fiber.mount} (which reads {@code cap.inboxPending}), so it
      // either observed the raised flag or the transition post's own
      // mounted read named it. The remaining race (a mount whose refresh
      // read the flag before the transition store while the transition
      // post marked the previous mount) is covered without the bit: the
      // dispatch loop re-reads {@code cap.inboxPending} directly at every
      // block boundary ({@code Dispatcher} CONTINUE arms), so delivery
      // still surfaces at the next safe point (INV-RTS-002); the summary
      // word stays a hint with the 1024-tick backstop (INV-RTS-004). This
      // saves one volatile {@code mountedFiber} read plus the
      // {@code markInboxPending} call per burst post on wake-heavy rings.
      if (!inboxPending) {
        inboxPending = true;
        // Wave 29P v2: record the post in the mounted fiber's summary word
        // with zero RMWs and zero scheduler/caps walks (one plain volatile
        // store on the first post after a drain) so the hot summary check
        // observes the post promptly without bouncing the line across
        // capability cores. Missing the mount (unmounted/queued fiber) is
        // safe: dispatch entry drains with a fresh inbox read before
        // running the fiber (INV-RTS-004: the inboxPending volatile
        // release-store above orders the post; the summary word is only a
        // hint with the 1024-tick drain backstop).
        Fiber mounted = mountedFiber;
        if (mounted != null) {
          mounted.markInboxPending();
        }
      }
    }

    @Override
    public void addFirst(Message m) {
      super.addFirst(m);
      raised();
    }

    @Override
    public void addLast(Message m) {
      super.addLast(m);
      raised();
    }

    // W283-s5b: super.add/super.offer would virtually re-enter the
    // addLast/offerLast overrides above and raise twice per post; the
    // super.offerLast forms queue identically (unbounded deque: add never
    // refuses) and raise exactly once here.
    @Override
    public boolean add(Message m) {
      boolean r = super.offerLast(m);
      raised();
      return r;
    }

    @Override
    public boolean offer(Message m) {
      boolean r = super.offerLast(m);
      raised();
      return r;
    }

    @Override
    public boolean offerFirst(Message m) {
      boolean r = super.offerFirst(m);
      raised();
      return r;
    }

    @Override
    public boolean offerLast(Message m) {
      boolean r = super.offerLast(m);
      raised();
      return r;
    }

    @Override
    public void push(Message m) {
      // W283-s5b: super.push would virtually re-enter addFirst and raise
      // twice; super.addFirst queues identically and raises once here.
      super.addFirst(m);
      raised();
    }

    @Override
    public boolean addAll(java.util.Collection<? extends Message> c) {
      boolean r = super.addAll(c);
      if (r) {
        raised();
      }
      return r;
    }
  }

  /**
   * Owning carrier thread for this capability (Addition A / O2T-D1/D2). Bound for
   * the capability loop via CAS; null when unbound. A second distinct live
   * carrier throws. Read/written only through {@link #casBind} / {@link #casUnbind}.
   */
  volatile Thread carrier;

  /**
   * Wave 29H: per-capability ADMINISTRATIVE in-dispatch marker. Names the
   * fiber currently inside {@code Dispatcher.run} on this capability (the
   * same record {@code Scheduler} used to keep in a {@code Map<Integer,
   * Fiber>}, now a direct field: zero boxing, zero hashing). Guarded by
   * {@link RtsLock#LOCK}; the lock is never held across {@code
   * Dispatcher.run}. Carries no Haskell state and is not a semantic root:
   * it only lets inbox application refuse to requeue the dispatching fiber
   * and lets the entry points refuse recursive carrier runs. Set before the
   * dispatch call, cleared in a finally for normal/Exception/Error returns.
   */
  Fiber dispatchingFiber;

  /**
   * D-015 deferred-migration owner-activity registration (administrative,
   * like the D-014 dispatch marker on {@link Scheduler}). The holder thread
   * and nesting depth of the current owner activity on this capability.
   * Guarded by {@link RtsLock#LOCK}; the registration persists while the
   * lock is released across dispatch, apply, and native waits. Managed only
   * through {@link OwnerActivity}. Carries no Haskell state and is not a
   * semantic root. There is no sticky abort field: only the outermost exit
   * outcome settles or aborts.
   */
  Thread ownerActivityThread;
  int ownerActivityDepth;

  /**
   * Wave 29I: per-depth {@link OwnerActivity} token pool (administrative,
   * like the depth registration above). Slot {@code i} caches the token
   * for nesting depth {@code i}; closed slots are rearmed and reused by
   * {@link OwnerActivity#begin}, so the steady-state dispatch/drain path
   * allocates nothing. Guarded by {@link RtsLock#LOCK}; carries no Haskell
   * state and is not a semantic root.
   */
  final OwnerActivity[] activityPool = new OwnerActivity[4];

  /**
   * Wave 29S: reusable fast-dispatch activity slot. {@link
   * Scheduler#tryBeginFastDispatch} stashes the (pooled, zero-alloc) owner
   * activity here and returns the fiber directly, so the hot dispatch turn
   * allocates no bundle object. Written under {@link RtsLock#LOCK} by the
   * owning carrier in {@code tryBeginFastDispatch}; consumed (read and
   * nulled) by the same carrier on {@code runFastDispatch} entry, so every
   * exit path — normal, {@code Exception}, or {@code Error} — retains no
   * {@code Fiber} or activity reference past dispatch (INV-HEAP-002).
   * Never a semantic root.
   */
  OwnerActivity fastDispatchAct;

  /** Back-reference for apply / forward; set by {@link Scheduler}. */
  Scheduler scheduler;

  public Capability(int id) {
    this.id = id;
  }

  /**
   * CAS-bind {@code self} as carrier (O2T-D1). Idempotent when already bound to
   * {@code self}. Replaces a dead prior carrier. Faults if another live thread
   * owns this capability.
   */
  void casBind(Thread self) {
    if (self == null) {
      throw rejectNullCarrier();
    }
    for (;;) {
      Thread prev = carrier;
      if (prev == self) {
        return;
      }
      if (prev == null) {
        if (CARRIER.compareAndSet(this, null, self)) {
          return;
        }
        continue;
      }
      if (!prev.isAlive()) {
        if (CARRIER.compareAndSet(this, prev, self)) {
          return;
        }
        continue;
      }
      throw secondCarrierFaultSlow();
    }
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold second-carrier fault of
   * {@link #casBind}, out of line so the bind fast path keeps zero {@code
   * invokedynamic} string concatenation. Never returns normally.
   */
  private static NullPointerException rejectNullCarrier() {
    return new NullPointerException("Capability carrier");
  }

  private IllegalStateException secondCarrierFaultSlow() {
    return new IllegalStateException(
        "second carrier for capability "
            .concat(Integer.toString(id))
            .concat(" (Addition A)"));
  }

  /**
   * Clear carrier when {@code self} still owns it (end of capability loop).
   *
   * <p>w290-e04: the CAS is guarded by an opaque self-equality read (See
   * Note [Single-Carrier Opaque Identity Read] in {@link RtsSwitchPoints}):
   * when this capability is bound to another thread (or unbound) the CAS
   * below could only fail, but attempting it still requests the carrier
   * cache line in exclusive state, bouncing it across cores on every
   * {@code Scheduler.unbindOtherCaps} sweep of a multi-capability step.
   * The opaque read keeps the line shared; only the actual owner's unbind
   * pays the exclusive CAS. Verdict-identical: {@code carrierOpaque() !=
   * self} proves the CAS would not have cleared anything (the field can
   * only change by bind/unbind CAS, and a lost race to a new binder still
   * fails the CAS exactly as before), so binding state observed by every
   * caller is unchanged (INV-RTS-001/004: no barrier added or removed on
   * the bind path, which keeps its volatile CAS).
   */
  void casUnbind(Thread self) {
    if (self == null) {
      throw rejectNullCarrier();
    }
    if (carrierOpaque() != self) {
      return;
    }
    CARRIER.compareAndSet(this, self, null);
  }

  /**
   * Opaque carrier read for the hot self-equality gates ({@link
   * Scheduler#postHandoffWakeLocked}, {@link Scheduler#tryDirectWakeLocked},
   * {@link Scheduler#tryChainNextLocked}). Verdict-identical to the volatile
   * read for self-equality (See Note [Single-Carrier Opaque Identity Read]
   * in {@link RtsSwitchPoints}); bind/unbind keep the volatile CAS above, and
   * every other reader keeps the volatile read.
   */
  Thread carrierOpaque() {
    return (Thread) CARRIER.getOpaque(this);
  }

  /**
   * W279-s4b: fused self-equality probe for the MVar single-carrier gates.
   * One opaque load on this capability (the object the gate already loaded
   * via {@code Fiber.mountedCap}) instead of the global registration probe:
   * a thread that is not this capability's carrier fails here without
   * paying the {@code Thread.currentThread()} + switchpoint-invoker legs of
   * {@link RtsSwitchPoints#isSingleCarrierCapability()}, which the callers
   * still evaluate conjunctively afterwards. Verdict-identical to {@code
   * carrierOpaque() == Thread.currentThread()} by construction (See Note
   * [Single-Carrier Opaque Identity Read] in {@link RtsSwitchPoints}: the
   * opaque read is verdict-identical for self-equality); it only ever
   * routes more executions to the CAS/locked lanes, never fewer
   * (INV-RTS-002/-004: no barrier added or removed, bind/unbind untouched).
   */
  boolean isCurrentCarrierOpaque() {
    return carrierOpaque() == Thread.currentThread();
  }

  public int runnable() {
    synchronized (RtsLock.LOCK) {
      return runq.size();
    }
  }

  /**
   * Drain this capability's owner inbox (W0.7 / WE-3 / W1.2).
   *
   * <p>Call only on the owning carrier at dispatcher semantic safe points or
   * the stepping capability's step ingress — never while holding
   * {@link RtsLock#LOCK} across an apply (O2-10). When a message's
   * {@link Fiber#capId} no longer names this capability, forward and do not
   * apply locally.
   */
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /**
   * Reusable poll batch for {@link #drainInbox} (w289-e04): the drain polls
   * up to this many messages per {@link RtsLock#LOCK} section instead of
   * one lock acquisition per message, applying each outside the lock in
   * FIFO order exactly like the one-by-one loop. Administrative scratch
   * only (INV-HEAP-002): every slot is nulled before its apply runs, so no
   * {@code Message} is retained past its application on any exit path.
   */
  static final int DRAIN_BATCH = 64;

  final Message[] drainBatch = new Message[DRAIN_BATCH];

  /**
   * Owner-thread reentrancy guard for {@link #drainBatch} (w289-e04): an
   * apply that nested-drains this capability must not overwrite the outer
   * batch's pending slots, so a nested drain polls one message at a time
   * into slot 0 (already-applied slots are {@code null} and slots past
   * the in-flight apply are untouched). Plain field: {@code drainInbox}
   * is owner-only, so only the owning carrier reads/writes it.
   */
  boolean drainActive;

  public void drainInbox() {
    // w289-e04 quiet fast path: in the fast runtime a clear
    // {@link #inboxPending} flag means the queue is empty modulo a post
    // still inside {@code PendingInbox.raised()} (queued but flag not yet
    // stored). Such a post publishes the flag before its {@code add*}
    // returns, so the next safe-point drain observes it -- the same
    // timing window the poll loop below already races. Skipping the
    // queue poll here saves one deque probe per quiet drain (the slow
    // step ingress drains unconditionally on cadence ticks). The
    // non-fast path keeps the exact poll semantics.
    // w294-e03: one volatile read serves both the quiet fast path and the
    // guarded clear below (was two reads of {@link #inboxPending} per
    // drain). Verdict-identical: a concurrent post raising the flag after
    // this read is observed at the next safe-point drain exactly as
    // before, and a post that raised it before the read is cleared below
    // with the tail re-raise still covering mid-drain posts
    // (INV-RTS-002/004).
    boolean pending = inboxPending;
    if (FAST_RUNTIME && !pending && !tryPutPending) {
      return;
    }
    // W3-5b: clear first so a post that lands mid-drain re-raises the flag;
    // anything still queued afterwards re-raises it below.
    // Slot 7D: the clear is guarded by a volatile read. Most safe-point
    // drains find the flag already false (the batch chains only on an empty
    // inbox and the throttle drain fires on schedule), so the guard saves
    // one MESI-exclusive volatile store per quiet drain. Verdict-identical:
    // skipping a redundant clear of an already-false flag changes no
    // post/drain interleaving (a post that lands around the drain still
    // re-raises through the store in PendingInbox.raised or the re-raise
    // below).
    if (pending) {
      inboxPending = false;
    }
    Scheduler s = scheduler;
    if (s == null) {
      return;
    }
    if (FAST_RUNTIME && inbox.isEmpty() && !tryPutPending) {
      return;
    }
    // D-015: the whole poll-apply loop runs inside an owner activity, also
    // for public/direct callers (nested-share when the caller already holds
    // one). Migration of fibers owned here defers until the outermost exit.
    OwnerActivity act = s.beginOwnerActivity(this);
    boolean normal = false;
    try {
      // w289-e04: poll in FIFO batches under one lock section per batch
      // (was one acquisition per message); applies still run unlocked,
      // in the same order, inside the same owner activity. A message
      // posted by an apply (or a foreign poster) lands in the queue and
      // is picked up by the next batch poll, exactly like the old loop.
      // A nested drain (apply re-entry) batches one slot at a time (see
      // {@link #drainActive}) so it cannot clobber the outer batch.
      boolean outermost = !drainActive;
      int batchCap = outermost ? drainBatch.length : 1;
      if (outermost) {
        drainActive = true;
      }
      try {
      // Pinned scheduleProcessInbox order: drain the inbox, then the
      // hs_try_putmvar queue, repeating while either is non-empty (a drained
      // put's taker wake may post a fresh inbox message to this capability).
        for (;;) {
          for (;;) {
            int n = 0;
            synchronized (RtsLock.LOCK) {
              Message msg;
              while (n < batchCap && (msg = inbox.pollFirst()) != null) {
                drainBatch[n++] = msg;
              }
            }
            if (n == 0) {
              break;
            }
            for (int i = 0; i < n; i++) {
              Message msg = drainBatch[i];
              drainBatch[i] = null;
              s.applyInboxMessage(this, msg);
            }
          }
          drainTryPutMVars();
          if (!tryPutPending && inbox.isEmpty()) {
            break;
          }
        }
      } finally {
        if (outermost) {
          drainActive = false;
        }
      }
      // w290-e04: guarded tail re-raise. A message still queued here was
      // inserted through PendingInbox, whose raised() already stored
      // inboxPending=true (the store happens-before this owner's read of
      // the flag in every interleaving where the insert completed, and a
      // still-in-flight insert re-raises itself); the unconditional store
      // therefore re-stored the same value, paying a MESI-exclusive
      // volatile store per drain that ended with a racing post. Reading
      // the flag first keeps the shared line shared when it is already
      // raised; when it reads false and the queue is non-empty the
      // re-raise store runs exactly as before, so a post landing after
      // the final poll is still observed at the next safe point
      // (INV-RTS-002/004, Slot 7D guarded-store shape).
      if (!inboxPending && (!inbox.isEmpty() || tryPutPending)) {
        inboxPending = true;
      }
      normal = true;
    } finally {
      if (normal) {
        act.markNormal();
      }
      act.close();
    }
  }
}
