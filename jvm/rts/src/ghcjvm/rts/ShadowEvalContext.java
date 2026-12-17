// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.IdentityHashMap;
import java.util.Map;
import java.util.Set;

/**
 * Peek-without-forcing heap inspector and transactional watch evaluator
 * (PRD Part II, Slice 5).
 *
 * <p>Default Variables/Scopes rendering never forces: every read below is a
 * single acquire (or plain) load — {@link Thunk#stateAcquire()}, {@link
 * Thunk#payload()}, {@link Thunk#refs()} — so inspecting a paused {@link
 * Fiber} issues zero {@code Thunk.claim} mutations on unevaluated thunks.
 * Blackhole ownership is reported, never disturbed.
 *
 * <p>Watch expressions run on an isolated child {@link Fiber} carrying a
 * non-null {@link ShadowEvalContext} with three rules (PRD section 4.3):
 * pre-existing heap {@link Thunk}s are strictly read-only (never claimed,
 * never {@code clearEnv}'d; results memoize privately in {@link #shadowMemo}
 * and are discarded on resume/step), allocations made during the watch epoch
 * follow the standard protocol, and any attempt to mutate a pre-existing
 * {@code MutVar#}/{@code MVar#}/{@code TVar#} or invoke impure FFI aborts
 * deterministically with {@link PureFenceAbort}.
 */
public final class ShadowEvalContext {

  /**
   * Deterministic abort for effectful watch expressions (PRD section 4.3
   * rule 3). Rendered as {@code <effectful watch blocked: <primop> —
   * click Force In-Place to execute>}.
   */
  public static final class PureFenceAbort extends RuntimeException {
    private static final long serialVersionUID = 1L;
    /** The refused primop (e.g. {@code writeMutVar#}). */
    public final String primop;
    /** Source span of the watch expression. */
    public final String span;

    public PureFenceAbort(String primop, String span) {
      super(abortMessage(primop));
      this.primop = primop;
      this.span = span;
    }

    /** DAP Variables-pane rendering. */
    public String render() {
      return "<effectful watch blocked: "
          + primop
          + " — click Force In-Place to execute>";
    }
  }

  private static final int MAX_RENDER_DEPTH = 6;
  private static final int MAX_RENDER_FIELDS = 8;

  /**
   * Cold abort-message builder (See Note [B3 Vec Spec Inline Budget] in
   * SpeculationProfiler): keeps the fence throw off the hot resolve path.
   */
  private static String abortMessage(String primop) {
    return "effectful watch blocked: " + primop;
  }

  /** Watch-epoch id; isolates one watch evaluation episode. */
  public final long watchEpochId;

  /**
   * Sentinel stored in {@link #shadowMemo} for a memoized {@code null}
   * payload (W293): one {@code get} then distinguishes hit-{@code null},
   * hit-value, and miss, where the old lane paid a second
   * {@code containsKey} lookup on every miss and null hit. Identity-only;
   * never escapes (translated back to {@code null} on return).
   */
  private static final Object NULL_RESULT = new Object();

  /**
   * Private memo of shadow-episode results, keyed by pre-existing thunk
   * identity. Never published as an indirection; discarded whole by {@link
   * #discard()} on resume/step (ADR 0019: non-semantic once the episode
   * ends).
   */
  private final IdentityHashMap<Thunk, Object> shadowMemo = new IdentityHashMap<>();

  /** Paused application fibers, for {@code <blackholed by ...>} labels. */
  private final IdentityHashMap<Fiber, Integer> pausedIds = new IdentityHashMap<>();

  public ShadowEvalContext(long watchEpochId) {
    this.watchEpochId = watchEpochId;
  }

  /** Register a paused application fiber under a small display id. */
  public void addPausedFiber(Fiber f, int displayId) {
    if (f != null) {
      pausedIds.put(f, displayId);
    }
  }

  /** Private memo size (test observable). */
  public int memoSize() {
    return shadowMemo.size();
  }

  /** Paused-fiber table size (test observable; must drain on discard). */
  int pausedCountForTests() {
    return pausedIds.size();
  }

  /**
   * Discard the whole shadow episode (resume/step). Clears both the
   * private memo and the paused-fiber id table, so a discarded episode
   * pins neither memo values nor application fibers (INV-HEAP-002).
   */
  public void discard() {
    shadowMemo.clear();
    pausedIds.clear();
  }

  /**
   * Pure-fence gate: a shadow watch fiber must call this before any
   * put/take on a pre-existing {@code MutVar#}/{@code MVar#}/{@code TVar#}
   * or any impure FFI call. Always aborts: the transactional episode has no
   * license to mutate pre-existing state.
   */
  public void fenceMutating(String primop, String span) {
    throw new PureFenceAbort(primop, span);
  }

  /**
   * Resolve a pre-existing thunk inside this shadow episode without forcing
   * it: evaluated payloads ride through (memoized privately), unevaluated
   * thunks stay symbolic, blackholed thunks report their owner. Zero
   * {@code claim} mutations on every path.
   */
  public Object resolveShadow(Thunk t) {
    if (t == null) {
      return null;
    }
    // W293: single lookup; NULL_RESULT marks a memoized null payload.
    // W308: a hit is revalidated against the live state in one acquire
    // read — a thunk memoized while unevaluated (identity result) or with
    // an older payload must not stay stale after the owning fiber
    // publishes (or re-publishes) an indirection during the watch epoch;
    // the refreshed payload replaces the memo entry in place.
    Object hit = shadowMemo.get(t);
    if (hit != null) {
      if (t.stateAcquire() == Thunk.INDIRECTION) {
        Object payload = t.payload();
        Object current = hit == NULL_RESULT ? null : hit;
        if (payload != current) {
          shadowMemo.put(t, payload == null ? NULL_RESULT : payload);
        }
        return payload;
      }
      return hit == NULL_RESULT ? null : hit;
    }
    int st = t.stateAcquire();
    Object result = st == Thunk.INDIRECTION ? t.payload() : t;
    shadowMemo.put(t, result == null ? NULL_RESULT : result);
    return result;
  }

  /**
   * Peek-without-forcing renderer: zero {@code Thunk.claim} mutations on
   * unevaluated thunks. {@code Con} fields render positionally, primitives
   * by value, unevaluated thunks as {@code <thunk: Module.fn (span) +
   * env(nW,nR)>}, blackholed thunks as {@code <blackholed by paused Fiber
   * #k>} (or {@code <blackholed>} when the owner is not a paused fiber).
   */
  public String peek(Object value) {
    return render(value, 0, pausedIds);
  }

  /** Static peek with no paused-fiber table. */
  public static String peekStatic(Object value) {
    return render(value, 0, null);
  }

  /**
   * B3 inline-budget dispatch shell (See Note [B3 Vec Spec Inline Budget] in
   * SpeculationProfiler): the thunk/con/blackhole arms live in outlined
   * helpers so this entry stays small; rendering is unchanged.
   */
  private static String render(Object value, int depth, Map<Fiber, Integer> ids) {
    if (value == null) {
      return "null";
    }
    if (depth > MAX_RENDER_DEPTH) {
      return "<…>";
    }
    if (value instanceof Thunk t) {
      return renderThunk(t, depth, ids);
    }
    if (value instanceof Con c) {
      return renderCon(c, depth, ids);
    }
    if (value instanceof String s) {
      return s;
    }
    if (value instanceof Number || value instanceof Boolean || value instanceof Character) {
      return String.valueOf(value);
    }
    return renderOther(value);
  }

  /** Cold unknown-shape rendering (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static String renderOther(Object value) {
    return "<" + value.getClass().getSimpleName() + ">";
  }

  /** Outlined thunk arm of {@link #render} (same labels, same reads). */
  private static String renderThunk(Thunk t, int depth, Map<Fiber, Integer> ids) {
    int st = t.stateAcquire();
    if (st == Thunk.INDIRECTION) {
      Object p = t.payload();
      if (p == null || p == t) {
        return thunkLabel(t) + " = <null>";
      }
      return thunkLabel(t) + " = " + render(p, depth + 1, ids);
    }
    if (st == Thunk.BLACKHOLE) {
      return renderBlackholed(t, ids);
    }
    int nw;
    int nr;
    try {
      nw = t.wordCount();
    } catch (RuntimeException e) {
      nw = -1;
    }
    try {
      nr = t.refCount();
    } catch (RuntimeException e) {
      nr = -1;
    }
    return renderThunkEnv(t, nw, nr);
  }

  /** Cold thunk-env label (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static String renderThunkEnv(Thunk t, int nw, int nr) {
    return "<thunk: " + thunkLabel(t) + " +env(" + nw + "W," + nr + "R)>";
  }

  /** Outlined blackhole arm of {@link #render} (same acquire-read owner rule). */
  private static String renderBlackholed(Thunk t, Map<Fiber, Integer> ids) {
    // P7-3: acquire-read owner (pairs with the publisher's release;
    // never disturbs the claim). Peek still never forces: no claim,
    // no clearEnv on any path.
    Fiber owner = t.blackholeOwnerAcquire();
    if (owner != null) {
      Integer k = ids == null ? null : ids.get(owner);
      return k == null
          ? "<blackholed by running fiber>"
          : renderPausedBlackholed(k);
    }
    return "<blackholed>";
  }

  /** Cold paused-fiber blackhole label (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static String renderPausedBlackholed(int k) {
    return "<blackholed by paused Fiber #" + k + ">";
  }

  /** Outlined con arm of {@link #render} (same arity caps, same fallbacks). */
  private static String renderCon(Con c, int depth, Map<Fiber, Integer> ids) {
    String name = c.info == null ? "Con" : c.info.name;
    if (name == null) {
      name = "Con";
    }
    // W293: read both counts once and reuse them for the arity test and
    // the field caps, instead of re-asking wordCount()/refCount() (the
    // old lane asked each twice). Same try/catch fallback either way.
    int wcAll;
    int rcAll;
    try {
      wcAll = c.wordCount();
      rcAll = c.refCount();
    } catch (RuntimeException e) {
      return renderConEnv(name);
    }
    if (wcAll + rcAll == 0) {
      return name;
    }
    StringBuilder sb = new StringBuilder(32);
    sb.append(name);
    sb.append('(');
    int shown = 0;
    try {
      int wc = Math.min(wcAll, MAX_RENDER_FIELDS);
      for (int i = 0; i < wc; i++) {
        if (shown > 0) {
          sb.append(',');
        }
        sb.append(c.word(i));
        shown++;
      }
      int rc = Math.min(rcAll, MAX_RENDER_FIELDS - shown);
      for (int i = 0; i < rc; i++) {
        if (shown > 0) {
          sb.append(',');
        }
        sb.append(render(c.ref(i), depth + 1, ids));
        shown++;
      }
    } catch (RuntimeException e) {
      sb.append("<env>");
    }
    sb.append(')');
    return sb.toString();
  }

  /** Cold con-env fallback (See Note [B3 Vec Spec Inline Budget] in SpeculationProfiler). */
  private static String renderConEnv(String name) {
    return name + "(<env>)";
  }

  private static String thunkLabel(Thunk t) {
    Info info = t.info;
    if (info == null || info.name == null) {
      return "thunk";
    }
    return info.name;
  }

  /**
   * True when {@code t} is blackholed by one of the paused application
   * fibers (the watch must report instead of deadlocking or duplicating
   * work, PRD section 4.3 rule 1).
   */
  public static boolean isBlackholedByPaused(Thunk t, Set<Fiber> paused) {
    // W293: the cheap null guards first, so a null paused set (or thunk)
    // costs no acquire reads; verdicts are unchanged.
    if (t == null || paused == null || t.stateAcquire() != Thunk.BLACKHOLE) {
      return false;
    }
    // P7-3: acquire-read owner, matching the peek path above.
    Fiber owner = t.blackholeOwnerAcquire();
    return owner != null && paused.contains(owner);
  }
}
