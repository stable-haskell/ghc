// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayList;
import java.util.List;

/**
 * An updatable thunk (Goal 0006; ADR 0013).
 *
 * <p>States are only {@link #UNEVALUATED}, {@link #BLACKHOLE} and
 * {@link #INDIRECTION}. Claim is a CAS; the result is published with a
 * release store on the state after plain payload writes. Observers acquire
 * the state before reading the payload.
 *
 * <p>Black-hole waiters register with a release store then recheck state
 * (ADR 0013 L3). {@link #publish} wakes each waiter exactly once. The Goal
 * 0006 harness resumes a fiber that returned {@link Abi#BLOCK}.
 */
public final class Thunk {
  public static final int UNEVALUATED = 0;
  public static final int BLACKHOLE = 1;
  public static final int INDIRECTION = 2;

  private static final VarHandle STATE;
  private static final VarHandle WAITERS;

  static {
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      STATE = lookup.findVarHandle(Thunk.class, "state", int.class);
      WAITERS = lookup.findVarHandle(Thunk.class, "waiters", List.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** Entry descriptor; kind {@link Abi#THUNK}. */
  public final Info info;

  /** Free word-lane variables captured at allocation (empty for a closed CAF). */
  private long[] words;
  /** Free reference-lane variables captured at allocation. */
  private Object[] refs;

  private int state;
  private Object payload;
  /** Waiter list; published with release, drained on publish. */
  private List<Fiber> waiters;

  public Thunk(Info info) {
    this(info, new long[0], new Object[0]);
  }

  public Thunk(Info info, long[] words, Object[] refs) {
    if (info == null || info.kind != Abi.THUNK || info.code == null) {
      throw new IllegalArgumentException("thunk requires a THUNK Info with a Code");
    }
    this.info = info;
    this.words = words == null ? new long[0] : words.clone();
    this.refs = refs == null ? new Object[0] : refs.clone();
    this.state = UNEVALUATED;
  }

  /**
   * Install free variables after construction (recursive let groups allocate
   * thunks first, then fill environments that name siblings).
   */
  public void setEnv(long[] words, Object[] refs) {
    if (state != UNEVALUATED) {
      throw new IllegalStateException("thunk env is fixed after claim");
    }
    this.words = words == null ? new long[0] : words.clone();
    this.refs = refs == null ? new Object[0] : refs.clone();
  }

  /** Acquire-read the state. */
  public int stateAcquire() {
    return (int) STATE.getAcquire(this);
  }

  /** The indirectee after a successful publish; null otherwise. */
  public Object payload() {
    return payload;
  }

  /**
   * Publish {@code value} as the thunk's result. Caller must be the claim
   * owner. Payload is written plain; state is release-published as
   * {@link #INDIRECTION}; waiters are woken exactly once.
   */
  public void publish(Object value) {
    payload = value;
    STATE.setRelease(this, INDIRECTION);
    @SuppressWarnings("unchecked")
    List<Fiber> ws = (List<Fiber>) WAITERS.getAndSet(this, null);
    if (ws != null) {
      for (Fiber w : ws) {
        w.blockedOn = null;
        w.r[0] = this;
      }
    }
    // A waiter that stored blockedOn after this drain rechecks below.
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
      return enterIndirectee(f, payload);
    }
    if (s == BLACKHOLE) {
      return parkWaiter(f);
    }
    if (!STATE.compareAndSet(this, UNEVALUATED, BLACKHOLE)) {
      // Lost the claim; retry enter (observer path or contending claim).
      return Abi.ENTER;
    }
    return beginEvaluation(f);
  }

  /** Test/harness: CAS claim without running the body. */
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
   * observer can see {@link #INDIRECTION} with a stale payload.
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
   * Synchronous unwind of an UPDATE frame (Goal 0007). CAS
   * {@link #BLACKHOLE} back to {@link #UNEVALUATED} and wake waiters so they
   * retry enter. A lost CAS means the thunk was already published.
   */
  public void revertBlackhole() {
    if (!STATE.compareAndSet(this, BLACKHOLE, UNEVALUATED)) {
      return;
    }
    @SuppressWarnings("unchecked")
    List<Fiber> ws = (List<Fiber>) WAITERS.getAndSet(this, null);
    if (ws != null) {
      for (Fiber w : ws) {
        w.blockedOn = null;
        w.r[0] = this;
      }
    }
  }

  /** Litmus L4: owner-death revert BLACKHOLE → UNEVALUATED (ADR 0013). */
  boolean revertOwnerDeathForTest() {
    return STATE.compareAndSet(this, BLACKHOLE, UNEVALUATED);
  }

  /** Litmus / harness: clear waiters without publishing (isolation). */
  void clearWaitersForTest() {
    WAITERS.set(this, null);
  }

  private int beginEvaluation(Fiber f) {
    if (!f.reserve(0, 2)) {
      return f.reserveFailed();
    }
    f.pushR(this);
    f.pushInfo(ThunkUpdate.frame());
    // Free variables become the body's argument registers (ADR 0012 §3).
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    if (refs.length == 0) {
      f.r[0] = null;
    }
    f.next = info;
    return Abi.CONTINUE;
  }

  /**
   * Register {@code f} as a waiter, recheck state, and either return the
   * result, retry, or park with {@link Abi#BLOCK}.
   *
   * <p>Waiter-list updates use CAS so concurrent registers cannot drop a
   * waiter (ADR 0013 L3; periodic review H1).
   */
  private int parkWaiter(Fiber f) {
    for (; ; ) {
      @SuppressWarnings("unchecked")
      List<Fiber> cur = (List<Fiber>) WAITERS.get(this);
      List<Fiber> next = new ArrayList<>(cur == null ? 1 : cur.size() + 1);
      if (cur != null) {
        next.addAll(cur);
      }
      next.add(f);
      if (WAITERS.compareAndSet(this, cur, next)) {
        break;
      }
    }
    int s = (int) STATE.getAcquire(this);
    if (s == INDIRECTION) {
      dropWaiter(f);
      f.blockedOn = null;
      return enterIndirectee(f, payload);
    }
    if (s == UNEVALUATED) {
      dropWaiter(f);
      f.blockedOn = null;
      return Abi.ENTER;
    }
    f.blockedOn = this;
    f.r[0] = this;
    // Recheck after the park mark so a publish that drained between the
    // list CAS and this store cannot leave the fiber blocked (ADR 0013 L3).
    int again = (int) STATE.getAcquire(this);
    if (again == INDIRECTION) {
      dropWaiter(f);
      f.blockedOn = null;
      return enterIndirectee(f, payload);
    }
    if (again == UNEVALUATED) {
      dropWaiter(f);
      f.blockedOn = null;
      return Abi.ENTER;
    }
    return Abi.BLOCK;
  }

  private int enterIndirectee(Fiber f, Object p) {
    if (p instanceof ApStack ap) {
      f.next = ap.entry();
      f.r[0] = null;
      return Abi.CONTINUE;
    }
    f.r[0] = p;
    return Abi.RETURN;
  }

  void dropWaiterForAsync(Fiber f) {
    dropWaiter(f);
  }

  private void dropWaiter(Fiber f) {
    for (; ; ) {
      @SuppressWarnings("unchecked")
      List<Fiber> cur = (List<Fiber>) WAITERS.get(this);
      if (cur == null) {
        return;
      }
      List<Fiber> next = new ArrayList<>(cur.size());
      for (Fiber w : cur) {
        if (w != f) {
          next.add(w);
        }
      }
      List<Fiber> published = next.isEmpty() ? null : next;
      if (WAITERS.compareAndSet(this, cur, published)) {
        return;
      }
    }
  }
}
