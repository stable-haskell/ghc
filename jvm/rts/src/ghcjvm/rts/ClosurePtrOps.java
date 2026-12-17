// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.ReferenceQueue;
import java.lang.ref.WeakReference;
import java.util.HashMap;
import java.util.Map;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Bounded JVM identity legs for the pointer-view primops behind
 * {@code GHC.Internal.Heap.Closures} (Goal 0005 lane w257-03; job-1692:
 * {@code aToWordzh} had no RTS leg, so 29 Pixel programs died at link time
 * with the {@code refused ... primcall operation aToWordzh} needle).
 *
 * <p>Pinned shapes (GHC 9.14 {@code primops.txt.pp} / {@code
 * GHC.Internal.Heap.Closures}): {@code aToWord# :: Any -> Word#}, {@code
 * reallyUnsafePtrEqualityUpToTag# :: Any -> Any -> Int#} ({@code
 * (lifted, lifted) -> [int]}), {@code addrToWord# :: Addr# -> Word#}, and
 * {@code wordToAddr# :: Word# -> Addr#}. Native lowers them to raw pointer
 * moves; the JVM object model has no tagged pointers and no machine
 * addresses for heap closures, so this slice bounds each leg:
 *
 * <ul>
 *   <li>{@code aToWord#} maps a lifted heap closure to a deterministic,
 *       process-stable identity word: the high 32 bits carry {@link
 *       System#identityHashCode}, the low 32 bits carry a per-identity
 *       sequence from a weak-identity handle table. The same live object
 *       answers the same word on every call; distinct live objects answer
 *       distinct words (the sequence, not the hash, carries uniqueness, so
 *       identity-hash collisions can never alias two objects). The
 *       mapping is stable across {@code System.gc()} and never {@code 0}
 *       (the sequence starts at 1, so {@code 0} stays reserved).</li>
 *   <li>{@code reallyUnsafePtrEqualityUpToTag#} is plain reference identity
 *       ({@code a == b}), exactly like the admitted {@code
 *       reallyUnsafePtrEquality#} eager/worker legs: the JVM has no GC tag
 *       bits to mask, so masking is the identity. This leg delegates to
 *       {@link HeapClosureOps#pointerEqualityUpToTag} so the two primops
 *       can never disagree. Nothing is entered, forced, unwrapped, or
 *       read: thunks (including bottom) compare by reference and never
 *       run, equal-valued but distinct closures compare unequal, and Java
 *       {@code null} compares identical only to itself.</li>
 *   <li>{@code addrToWord#} answers the machine word only where one
 *       exists: {@link Addr.Profile#PURE} answers its token, {@link
 *       Addr.Profile#NATIVE} answers its absolute address. {@link
 *       Addr.Profile#MANAGED} (identity only, no machine word) and {@link
 *       Addr.Profile#STATIC} (a byte[] literal, not a machine address)
 *       refuse loudly rather than fabricating native bits.</li>
 *   <li>{@code wordToAddr#} builds a {@link Addr.Profile#PURE} token only
 *       (never native, never managed): the exact inverse of the PURE leg
 *       of {@code addrToWord#}. {@code 0} maps to {@link Addr#nullAddr}.</li>
 * </ul>
 *
 * <p>INV-HEAP-005: no raw closure reference escapes to arbitrary Java. The
 * handle table is private, keyed by identity-weak references that are
 * never exposed; there is deliberately NO {@code Word -> Object} inverse
 * (a word never resurrects its referent). Table entries hold their keys
 * weakly, so interned closures die normally and the table is bounded by
 * the live set (administrative, non-semantic roots only). {@code
 * wordToAddr#} mints pure tokens, never object handles.
 */
public final class ClosurePtrOps {
  private ClosurePtrOps() {}

  /**
   * Weak-identity handle-table key: equality is referent identity
   * ({@code ==} on two live referents), hashed by the referent's {@link
   * System#identityHashCode} pinned at creation (stable after clearing).
   * A cleared key never equals a live lookup, so dead entries are
   * invisible to reads even before the next write-side expunge drains them.
   */
  private static final class HandleKey extends WeakReference<Object> {
    private final int hash;

    HandleKey(Object referent, ReferenceQueue<Object> queue) {
      super(referent, queue);
      hash = System.identityHashCode(referent);
    }

    @Override
    public int hashCode() {
      return hash;
    }

    @Override
    public boolean equals(Object o) {
      if (this == o) {
        return true;
      }
      if (!(o instanceof HandleKey other)) {
        return false;
      }
      Object mine = get();
      Object yours = other.get();
      return mine != null && mine == yours;
    }
  }

  /** Guard for {@link #TABLE} and {@link #DEAD}; every access expunges first. */
  private static final Map<HandleKey, Long> TABLE = new HashMap<>();

  private static final ReferenceQueue<Object> DEAD = new ReferenceQueue<>();

  /** Per-identity sequences; starts at 1 so no handle word is ever 0. */
  private static final AtomicLong NEXT_SEQ = new AtomicLong(1L);

  private static void expungeLocked() {
    for (; ; ) {
      HandleKey dead = (HandleKey) DEAD.poll();
      if (dead == null) {
        return;
      }
      TABLE.remove(dead);
    }
  }

  /**
   * {@code aToWord#}: deterministic identity word for a lifted heap closure.
   *
   * <p>Accepted input is exactly {@link Con}, {@link Thunk}, or {@link Pap}
   * (constructors, functions via {@link Pap#ofFunction}, PAPs, and thunks —
   * opaque identity here, never entered). The input is never forced: a
   * throwing or unevaluated thunk passes through untouched (its code never
   * runs, its state never read). Everything else refuses loudly with {@code
   * REFUSED}: null, {@link Addr}, numerics, strings, and every other
   * non-closure carrier. The refusal leaves the input untouched.
   *
   * @param closure the lifted heap closure; never forced, never entered
   * @return the process-stable identity word (never {@code 0})
   * @throws IllegalStateException with {@code REFUSED} on null or any
   *     non-closure carrier
   */
  public static long aToWord(Object closure) {
    if (!(closure instanceof Con || closure instanceof Thunk || closure instanceof Pap)) {
      throw new IllegalStateException(
          "REFUSED: aToWord# requires a lifted heap closure"
              + " (constructor, function/PAP, or thunk; never forced), got "
              + describe(closure));
    }
    int hash = System.identityHashCode(closure);
    synchronized (TABLE) {
      expungeLocked();
      HandleKey probe = new HandleKey(closure, DEAD);
      Long seq = TABLE.get(probe);
      if (seq == null) {
        // Skip the low-zero sequence so the minted word can never be 0
        // even after the u32 sequence wraps (W305).
        do {
          seq = NEXT_SEQ.getAndIncrement();
        } while ((seq & 0xFFFFFFFFL) == 0L);
        TABLE.put(probe, seq);
      }
      return ((long) hash << 32) | (seq & 0xFFFFFFFFL);
    }
  }

  /**
   * {@code reallyUnsafePtrEqualityUpToTag#}: pointer identity ignoring GC
   * tags (used by {@code areBoxesEqual} in {@code
   * GHC.Internal.Heap.Closures}).
   *
   * <p>Delegates to {@link HeapClosureOps#pointerEqualityUpToTag} so both
   * primops share one semantic: reference identity, nothing entered.
   *
   * @param a the first box; never entered
   * @param b the second box; never entered
   * @return {@code 1} when both operands are the identical reference,
   *     {@code 0} otherwise
   */
  public static int reallyUnsafePtrEqualityUpToTag(Object a, Object b) {
    return HeapClosureOps.pointerEqualityUpToTag(a, b);
  }

  /**
   * {@code addrToWord#}: the machine word behind an address, bounded to
   * profiles that have one.
   *
   * <p>PURE answers its token; NATIVE answers its absolute address (an
   * already-closed segment refuses from the guard). MANAGED and STATIC
   * refuse loudly: a managed identity address has no machine word and a
   * static literal is not a machine address, so answering the token would
   * fabricate native bits for downstream word arithmetic.
   *
   * @param addr the address; null, MANAGED, STATIC, and closed-native
   *     inputs refuse
   * @return the machine word, viewed unsigned
   * @throws IllegalStateException with {@code REFUSED} on every rejected input
   */
  public static long addrToWord(Addr addr) {
    if (addr == null) {
      throw new IllegalStateException("REFUSED: addrToWord# with null Addr");
    }
    try {
      return addr.wordBits();
    } catch (IllegalStateException refused) {
      throw new IllegalStateException(
          "REFUSED: addrToWord# requires a PURE or live NATIVE Addr (MANAGED identity"
              + " and STATIC literals have no machine word), got "
              + addr.profile(),
          refused);
    }
  }

  /**
   * {@code wordToAddr#}: mint a PURE token address from a machine word.
   *
   * <p>Bounded: the result is always {@link Addr.Profile#PURE} (never
   * native, never managed), so no word can conjure native memory or a
   * heap identity. Total: {@code 0} maps to the {@link Addr#nullAddr}
   * singleton.
   *
   * @param word the machine word, viewed unsigned
   * @return the PURE token address
   */
  public static Addr wordToAddr(long word) {
    return Addr.pure(word);
  }

  /**
   * Status entry for {@code aToWord#}: one lifted box in, one {@code Word#}
   * out. The word arrives in {@code f.w[0]} on {@link Abi#RETURN} (stale
   * reference registers cleared, the result carries no refs); refusals
   * arrive as {@link Abi#FAULT} with the {@code REFUSED} diagnostic.
   * Straight-line: never enters, never bounces, never parks.
   *
   * @param f the running fiber; non-null
   * @param closure the closure to identify; never entered
   * @return {@link Abi#RETURN} or {@link Abi#FAULT}
   * @throws NullPointerException when {@code f} is null
   */
  public static int aToWordzh(Fiber f, Object closure) {
    if (f == null) {
      throw new NullPointerException("ClosurePtrOps.aToWordzh fiber");
    }
    final long word;
    try {
      word = aToWord(closure);
    } catch (IllegalStateException refused) {
      return f.fault(refused.getMessage());
    }
    f.w[0] = word;
    clearStaleRefs(f);
    return Abi.RETURN;
  }

  /**
   * Status entry for {@code reallyUnsafePtrEqualityUpToTag#}: two lifted
   * boxes in, one {@code Int#} out. The {@code 1}/{@code 0} verdict arrives
   * in {@code f.w[0]} (stale reference registers cleared, the result
   * carries no refs). Total: nulls compare by identity, never faults.
   * Straight-line: never enters, never bounces, never parks.
   *
   * @param f the running fiber; non-null
   * @param a the first box; never entered
   * @param b the second box; never entered
   * @return {@link Abi#RETURN}
   * @throws NullPointerException when {@code f} is null
   */
  public static int reallyUnsafePtrEqualityUpToTag(Fiber f, Object a, Object b) {
    if (f == null) {
      throw new NullPointerException("ClosurePtrOps.reallyUnsafePtrEqualityUpToTag fiber");
    }
    f.w[0] = reallyUnsafePtrEqualityUpToTag(a, b);
    clearStaleRefs(f);
    return Abi.RETURN;
  }

  /**
   * Status entry for {@code addrToWord#}: one {@code Addr#} in, one {@code
   * Word#} out. The word arrives in {@code f.w[0]} on {@link Abi#RETURN}
   * (stale reference registers cleared); non-Addr carriers and
   * wordless profiles arrive as {@link Abi#FAULT} with the {@code REFUSED}
   * diagnostic. Straight-line: never bounces, never parks.
   *
   * @param f the running fiber; non-null
   * @param carrier the address; must be an {@link Addr}
   * @return {@link Abi#RETURN} or {@link Abi#FAULT}
   * @throws NullPointerException when {@code f} is null
   */
  public static int addrToWord(Fiber f, Object carrier) {
    if (f == null) {
      throw new NullPointerException("ClosurePtrOps.addrToWord fiber");
    }
    if (!(carrier instanceof Addr addr)) {
      return f.fault("REFUSED: addrToWord# requires an Addr# carrier, got " + describe(carrier));
    }
    final long word;
    try {
      word = addrToWord(addr);
    } catch (IllegalStateException refused) {
      return f.fault(refused.getMessage());
    }
    f.w[0] = word;
    clearStaleRefs(f);
    return Abi.RETURN;
  }

  /**
   * Status entry for {@code wordToAddr#}: one {@code Word#} in, one {@code
   * Addr#} out. The PURE address arrives in {@code f.r[0]} on {@link
   * Abi#RETURN}; like {@code anyToAddr#}, stale registers are otherwise
   * left alone. Total: every word mints a PURE token, never faults.
   * Straight-line: never bounces, never parks.
   *
   * @param f the running fiber; non-null
   * @param word the machine word, viewed unsigned
   * @return {@link Abi#RETURN}
   * @throws NullPointerException when {@code f} is null
   */
  public static int wordToAddr(Fiber f, long word) {
    if (f == null) {
      throw new NullPointerException("ClosurePtrOps.wordToAddr fiber");
    }
    f.r[0] = wordToAddr(word);
    return Abi.RETURN;
  }

  /** The result carries no refs: stale reference registers are cleared. */
  private static void clearStaleRefs(Fiber f) {
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = null;
    }
  }

  private static String describe(Object o) {
    return o == null ? "null" : o.getClass().getName();
  }
}
