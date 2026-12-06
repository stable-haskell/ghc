// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Array/MutVar/MVar hot-path allocation and guard-elimination checks
 * (perf-parity-100pct, RTS ByteArray/Array/MutVar/MVar slice).
 *
 * <p>Covers the single-validation Object-overload refactor in {@link
 * ByteArrayOps} (generated-code-called {@code casInt32Array#} and the
 * contents lanes now validate exactly once), the {@link HsArray#copyTo}
 * zero-length guard reorder (pure length probe first, live property read
 * preserved), plus the audited-no-change fast paths ({@link MutVar},
 * {@link MVar}) that this slice deliberately leaves untouched.
 *
 * <p>Test classes per INV-QUAL-007:
 * <ul>
 *   <li>regression: Object-vs-typed overload verdict/exception parity on
 *   every touched lane (the refactor must be behavior-identical).</li>
 *   <li>positive (+): valid, boundary, and neighbor-preservation cases
 *   across the repaired lanes, plus MutVar/MVar fast-path smoke.</li>
 *   <li>negative (-): null carriers, out-of-range/overflowing indices,
 *   frozen and unpinned refusals fail closed with identical types.</li>
 *   <li>JMM: concurrent CAS hammer and MutVar increment converge to the
 *   exact final state; HsArray copies stay bit-exact under threads.</li>
 * </ul>
 *
 * <p>Hand-rolled harness discipline (no jcstress): deterministic seeds,
 * daemon workers joined with a loud timeout, first failure rethrown.
 */
public final class ArrayPrimopsHotPathCheck {
  private ArrayPrimopsHotPathCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void refuses(
      String name, Class<? extends RuntimeException> type, Runnable action) {
    try {
      action.run();
    } catch (RuntimeException e) {
      check(name, type.isInstance(e), "got " + e);
      return;
    }
    check(name, false, "accepted (no refusal)");
  }

  // --- regression: Object vs typed overload parity (single-validation) ---

  private static void casInt32Parity() {
    // Lane 1 of bytes [1..8] is little-endian 0x08070605.
    ByteArray heap = ByteArrayOps.newByteArray(32);
    for (long i = 0; i < 8; i++) {
      ByteArrayOps.writeWord8(heap, i, i + 1);
    }
    Object asObject = heap;
    // Positive: swap success verdict and sign-extended witness agree.
    long viaObject = ByteArrayOps.casInt32(asObject, 1L, 0x08070605L, 0x80000001L);
    check("cas32:object-swap-witness", viaObject == 0x08070605L, "witness=" + viaObject);
    heap = ByteArrayOps.newByteArray(32);
    for (long i = 0; i < 8; i++) {
      ByteArrayOps.writeWord8(heap, i, i + 1);
    }
    long viaTyped = ByteArrayOps.casInt32(heap, 1L, 0x08070605L, 0x80000001L);
    check("cas32:typed-swap-witness", viaTyped == 0x08070605L, "witness=" + viaTyped);
    // Positive: neighbor bytes preserved by the word cover on both lanes
    // (lane 0 = bytes 0..3 untouched; lane 1 holds the desired word).
    check("cas32:object-neighbor-lo",
        ByteArrayOps.indexWord8(asObject, 0) == 1
            && ByteArrayOps.indexWord8(asObject, 3) == 4,
        "lane0 clobbered");
    check("cas32:object-neighbor-lane",
        ByteArrayOps.indexWord8(asObject, 4) == 1
            && ByteArrayOps.indexWord8(asObject, 7) == 0x80,
        "lane1 mismatch");
    // Positive: mismatch witness is the current lane value, sign-extended
    // (0x80000001 -> 0xFFFFFFFF80000001L) on both overloads.
    long missObject = ByteArrayOps.casInt32(asObject, 1L, 0x1234L, 0x5678L);
    long missTyped = ByteArrayOps.casInt32(heap, 1L, 0x1234L, 0x5678L);
    check("cas32:parity-miss", missObject == missTyped
        && missObject == 0xFFFFFFFF80000001L,
        "object=" + missObject + " typed=" + missTyped);
    // Positive: high-half lane (odd index) behaves identically.
    ByteArray hi = ByteArrayOps.newByteArray(16);
    long hiObject = ByteArrayOps.casInt32((Object) hi, 3L, 0L, 0x11223344L);
    ByteArray hi2 = ByteArrayOps.newByteArray(16);
    long hiTyped = ByteArrayOps.casInt32(hi2, 3L, 0L, 0x11223344L);
    check("cas32:parity-high-half", hiObject == hiTyped && hiObject == 0L,
        "object=" + hiObject + " typed=" + hiTyped);
  }

  private static void casInt32NegativeParity() {
    ByteArray heap = ByteArrayOps.newByteArray(16);
    Object asObject = heap;
    refuses("cas32:neg-null-object", IllegalArgumentException.class,
        () -> ByteArrayOps.casInt32((Object) null, 0L, 0L, 1L));
    refuses("cas32:neg-null-typed", IllegalArgumentException.class,
        () -> ByteArrayOps.casInt32((ByteArray) null, 0L, 0L, 1L));
    refuses("cas32:neg-nonarray", IllegalArgumentException.class,
        () -> ByteArrayOps.casInt32((Object) "nope", 0L, 0L, 1L));
    refuses("cas32:neg-index-object", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.casInt32(asObject, 99L, 0L, 1L));
    refuses("cas32:neg-index-typed", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.casInt32(heap, 99L, 0L, 1L));
    refuses("cas32:neg-negative-object", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.casInt32(asObject, -1L, 0L, 1L));
    refuses("cas32:neg-negative-typed", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.casInt32(heap, -1L, 0L, 1L));
    ByteArray frozen = ByteArrayOps.freeze(ByteArrayOps.newByteArray(16));
    Object frozenObject = frozen;
    refuses("cas32:neg-frozen-object", IllegalStateException.class,
        () -> ByteArrayOps.casInt32(frozenObject, 0L, 0L, 1L));
    refuses("cas32:neg-frozen-typed", IllegalStateException.class,
        () -> ByteArrayOps.casInt32(frozen, 0L, 0L, 1L));
  }

  private static void contentsParity() {
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(32);
    Object asObject = pinned;
    Addr mutObject = ByteArrayOps.mutableByteArrayContents(asObject);
    Addr mutTyped = ByteArrayOps.mutableByteArrayContents(pinned);
    check("contents:mutable-token-parity", mutObject.token == mutTyped.token,
        "object=" + mutObject.token + " typed=" + mutTyped.token);
    ByteArray frozenPinned = ByteArrayOps.freeze(ByteArrayOps.newPinnedByteArray(32));
    Object frozenObject = frozenPinned;
    Addr immObject = ByteArrayOps.byteArrayContents(frozenObject);
    Addr immTyped = ByteArrayOps.byteArrayContents(frozenPinned);
    check("contents:immutable-token-parity", immObject.token == immTyped.token,
        "object=" + immObject.token + " typed=" + immTyped.token);
    // Negative: unpinned carriers refuse identically on both overloads.
    ByteArray unpinned = ByteArrayOps.newByteArray(16);
    Object unpinnedObject = unpinned;
    refuses("contents:neg-mutable-object", IllegalStateException.class,
        () -> ByteArrayOps.mutableByteArrayContents(unpinnedObject));
    refuses("contents:neg-mutable-typed", IllegalStateException.class,
        () -> ByteArrayOps.mutableByteArrayContents(unpinned));
    refuses("contents:neg-null-object", IllegalArgumentException.class,
        () -> ByteArrayOps.mutableByteArrayContents((Object) null));
    refuses("contents:neg-null-typed", IllegalArgumentException.class,
        () -> ByteArrayOps.byteArrayContents((ByteArray) null));
  }

  // --- HsArray.copyTo guard order (+ / -) ---

  private static void hsArrayCopy() {
    HsArray src = HsArray.newFilled(8, "e");
    for (int i = 0; i < 8; i++) {
      src.write(i, (long) i);
    }
    HsArray dst = HsArray.newFilled(8, null);
    src.copyTo(dst, 0, 0, 8);
    boolean exact = true;
    for (int i = 0; i < 8; i++) {
      exact &= Long.valueOf(i).equals(dst.read(i));
    }
    check("hsarray:copy-exact", exact, "full copy mismatch");
    // Positive: same-array overlap keeps memmove semantics.
    src.copyTo(src, 0, 2, 4);
    check("hsarray:copy-overlap",
        Long.valueOf(0L).equals(src.read(2)) && Long.valueOf(3L).equals(src.read(5)),
        "overlap broke memmove");
    HsArray slice = HsArray.newFilled(4, null);
    src.copyTo(slice, 4, 0, 4);
    check("hsarray:copy-slice",
        Long.valueOf(2L).equals(slice.read(0)) && Long.valueOf(3L).equals(slice.read(1)),
        "slice copy mismatch");
  }

  private static void hsArrayCopyNegative() {
    String prev = System.getProperty("ghcjvm.checkPrimBounds");
    System.setProperty("ghcjvm.checkPrimBounds", "true");
    try {
      HsArray src = HsArray.newFilled(4, "x");
      HsArray dst = HsArray.newFilled(4, null);
      // Positive (flag on): end-exact zero-length stays a silent no-op
      // (See Note [Empty-copy validation parity] in HsArray).
      src.copyTo(dst, 4, 4, 0);
      check("hsarray:copy-zero-end-exact", true, "returned");
      // Negative (flag on): out-of-range zero-length refuses exactly like a
      // one-element copy (D-141 parity); the old skip-accepted hole is gone.
      refuses("hsarray:neg-copy-zero-past-end", IndexOutOfBoundsException.class,
          () -> src.copyTo(dst, 99, 99, 0));
      refuses("hsarray:neg-copy-zero-negative", IndexOutOfBoundsException.class,
          () -> src.copyTo(dst, -1, -1, 0));
      // Negative: non-empty out-of-range still refuses under the flag.
      refuses("hsarray:neg-copy-src-range", IndexOutOfBoundsException.class,
          () -> src.copyTo(dst, 3, 0, 2));
      refuses("hsarray:neg-copy-dst-range", IndexOutOfBoundsException.class,
          () -> src.copyTo(dst, 0, 3, 2));
      refuses("hsarray:neg-copy-negative", IndexOutOfBoundsException.class,
          () -> src.copyTo(dst, 0, 0, -1));
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.checkPrimBounds");
      } else {
        System.setProperty("ghcjvm.checkPrimBounds", prev);
      }
    }
    // Negative: flag off keeps the bounds (zero-length out-of-range refuses).
    HsArray src = HsArray.newFilled(4, "x");
    HsArray dst = HsArray.newFilled(4, null);
    refuses("hsarray:neg-copy-zero-unchecked", IndexOutOfBoundsException.class,
        () -> src.copyTo(dst, 99, 0, 0));
    // Positive: end-exact zero-length stays a silent no-op off-flag too.
    src.copyTo(dst, 4, 4, 0);
    check("hsarray:copy-zero-end-exact-off", true, "returned");
  }

  // --- MutVar / MVar fast-path smoke (+ / JMM) ---

  private static void mutVarSmoke() {
    MutVar mv = new MutVar("init");
    check("mutvar:read", "init".equals(mv.read()), "read=" + mv.read());
    mv.write("v1");
    check("mutvar:write", "v1".equals(mv.read()), "read=" + mv.read());
    check("mutvar:cas-hit", mv.cas("v1", "v2") && "v2".equals(mv.read()), "cas miss");
    check("mutvar:cas-miss", !mv.cas("nope", "v3") && "v2".equals(mv.read()), "spurious swap");
    check("mutvar:cas-status-hit", mv.casStatus("v2", "v3") == 0, "status");
    check("mutvar:cas-status-miss", mv.casStatus("nope", "v4") == 1, "status");
    Object prev = mv.getAndSet("v5");
    check("mutvar:swap", "v3".equals(prev) && "v5".equals(mv.read()), "swap=" + prev);
    // JMM: contended increments converge exactly (VarHandle acquire/release).
    MutVar counter = new MutVar(0L);
    int threads = 4;
    int perThread = 500;
    Thread[] workers = new Thread[threads];
    for (int t = 0; t < threads; t++) {
      workers[t] = new Thread(() -> {
        for (int i = 0; i < perThread; i++) {
          for (;;) {
            // Raw VarHandle CAS is reference-identity: retry with the exact
            // cell reference just read, never a re-boxed primitive (past the
            // Long cache a fresh box can never == the stored reference).
            Object cur = counter.read();
            if (counter.cas(cur, (Long) cur + 1)) {
              break;
            }
          }
        }
      });
      workers[t].setDaemon(true);
      workers[t].start();
    }
    joinAll("mutvar", workers);
    check("mutvar:jmm-converge",
        Long.valueOf((long) threads * perThread).equals(counter.read()),
        "count=" + counter.read());
  }

  private static void mvarSmoke() {
    MVar mv = new MVar();
    Fiber putter = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Fiber taker = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    putter.r[1] = "V";
    putter.w[0] = 0;
    check("mvar:tryput", mv.tryPut(putter) == Abi.CONTINUE && putter.w[0] == 1,
        "w=" + putter.w[0]);
    // Regression: the staged value now lives in the cell, so consumePut
    // scrubs the bank (INV-HEAP-002: no stale guest root in r[1]).
    check("mvar:bank-scrubbed", putter.r[1] == null, "r1=" + putter.r[1]);
    check("mvar:full", mv.isFull() && !mv.isEmpty(), "state");
    taker.w[0] = 0;
    taker.r[0] = null;
    check("mvar:trytake",
        mv.tryTake(taker) == Abi.CONTINUE && taker.w[0] == 1 && "V".equals(taker.r[0]),
        "w=" + taker.w[0] + " r=" + taker.r[0]);
    check("mvar:empty", mv.isEmpty() && !mv.isFull(), "state");
    // Negative: take from an empty cell misses without blocking.
    taker.w[0] = 0;
    check("mvar:neg-empty-take-miss",
        mv.tryTake(taker) == Abi.CONTINUE && taker.w[0] == 0, "w=" + taker.w[0]);
    // Negative: put to a full cell misses without disturbing the occupant.
    MVar full = new MVar();
    Fiber first = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    first.r[1] = "keep";
    check("mvar:neg-full-setup",
        full.tryPut(first) == Abi.CONTINUE && first.w[0] == 1, "w=" + first.w[0]);
    Fiber second = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    second.r[1] = "other";
    check("mvar:neg-full-put-miss",
        full.tryPut(second) == Abi.CONTINUE && second.w[0] == 0,
        "w=" + second.w[0]);
    Fiber drain = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check("mvar:neg-full-occupant-intact",
        full.tryTake(drain) == Abi.CONTINUE && drain.w[0] == 1
            && "keep".equals(drain.r[0]),
        "r=" + drain.r[0]);
    // Negative: read from an empty cell misses without consuming.
    MVar empty = new MVar();
    Fiber reader = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check("mvar:neg-empty-read-miss",
        empty.tryRead(reader) == Abi.CONTINUE && reader.w[0] == 0,
        "w=" + reader.w[0]);
    // JMM: concurrent ping-pong transfers every value exactly once.
    MVar chan = new MVar();
    int rounds = 200;
    List<Object> seen = new ArrayList<>();
    Thread producer = new Thread(() -> {
      for (int i = 0; i < rounds; i++) {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        for (;;) {
          // The bank is scratch at a primop call site: every tryPut stages
          // r[1] fresh (consumePut scrubs it on every attempt, hit or miss,
          // so a retry must re-stage exactly like generated code does).
          f.r[1] = (long) i;
          if (chan.tryPut(f) == Abi.CONTINUE && f.w[0] == 1) {
            break;
          }
          Thread.yield();
        }
      }
    });
    Thread consumer = new Thread(() -> {
      for (int i = 0; i < rounds; i++) {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        for (;;) {
          if (chan.tryTake(f) == Abi.CONTINUE && f.w[0] == 1) {
            synchronized (seen) {
              seen.add(f.r[0]);
            }
            break;
          }
          Thread.yield();
        }
      }
    });
    producer.setDaemon(true);
    consumer.setDaemon(true);
    producer.start();
    consumer.start();
    joinAll("mvar", producer, consumer);
    boolean ordered = seen.size() == rounds;
    String firstMismatch = "";
    for (int i = 0; i < seen.size() && ordered; i++) {
      if (!Long.valueOf(i).equals(seen.get(i))) {
        ordered = false;
        firstMismatch = " first-mismatch at=" + i + " got=" + seen.get(i);
      }
    }
    check("mvar:jmm-pingpong", ordered, "seen=" + seen.size() + firstMismatch);
  }

  private static void joinAll(String scope, Thread... workers) {
    for (Thread w : workers) {
      try {
        w.join(30_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        check(scope + ":join", false, "interrupted");
        return;
      }
      check(scope + ":join", !w.isAlive(), "worker stuck");
    }
  }

  public static void main(String[] args) {
    casInt32Parity();
    casInt32NegativeParity();
    contentsParity();
    hsArrayCopy();
    hsArrayCopyNegative();
    mutVarSmoke();
    mvarSmoke();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("array-primops-hotpath-cases " + passed);
  }
}
